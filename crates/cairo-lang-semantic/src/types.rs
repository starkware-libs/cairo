use cairo_lang_debug::DebugWithDb;
use cairo_lang_defs::db::DefsGroup;
use cairo_lang_defs::diagnostic_utils::StableLocation;
use cairo_lang_defs::ids::{
    EnumId, ExternTypeId, GenericParamId, GenericTypeId, LanguageElementId, ModuleId,
    NamedLanguageElementId, StructId, TopLevelLanguageElementId, TraitTypeId,
};
use cairo_lang_diagnostics::{DiagnosticAdded, Maybe};
use cairo_lang_filesystem::db::FilesGroup;
use cairo_lang_filesystem::ids::{CrateId, Tracked};
use cairo_lang_proc_macros::{HeapSize, SemanticObject};
use cairo_lang_syntax::attribute::consts::MUST_USE_ATTR;
use cairo_lang_syntax::node::ast::PathSegment;
use cairo_lang_syntax::node::helpers::generated_function_path;
use cairo_lang_syntax::node::ids::SyntaxStablePtrId;
use cairo_lang_syntax::node::{TypedStablePtr, TypedSyntaxNode, ast};
use cairo_lang_utils::ordered_hash_map::OrderedHashMap;
use cairo_lang_utils::ordered_hash_set::OrderedHashSet;
use cairo_lang_utils::{Intern, OptionFrom, define_short_id, extract_matches, try_extract_matches};
use itertools::{Itertools, chain};
use num_bigint::BigInt;
use num_traits::{ToPrimitive, Zero};
use salsa::Database;
use sha3::{Digest, Keccak256};

use crate::corelib::{
    CorelibSemantic, concrete_copy_trait, concrete_destruct_trait, concrete_drop_trait,
    concrete_panic_destruct_trait, core_box_ty, get_usize_ty, unit_ty,
};
use crate::diagnostic::SemanticDiagnosticKind::{self, *};
use crate::diagnostic::{NotFoundItemType, SemanticDiagnostics, SemanticDiagnosticsBuilder};
use crate::expr::compute::{ComputationContext, compute_expr_semantic};
use crate::expr::inference::canonic::{CanonicalTrait, ResultNoErrEx};
use crate::expr::inference::solver::{SemanticSolver, SolutionSet};
use crate::expr::inference::{InferenceData, InferenceError, InferenceId, TypeVar};
use crate::helper::ModuleHelper;
use crate::items::attribute::SemanticQueryAttrs;
use crate::items::constant::{ConstValue, ConstValueId, resolve_const_expr_and_evaluate};
use crate::items::enm::{EnumSemantic, SemanticEnumEx};
use crate::items::extern_type::ExternTypeSemantic;
use crate::items::generics::{
    GenericParamSemantic, concrete_key_name, displayable_concrete, names_hash,
};
use crate::items::imp::{ImplId, ImplLongId, ImplLookupContext, ImplLookupContextId, ImplSemantic};
use crate::items::structure::StructSemantic;
use crate::resolve::{ResolutionContext, ResolvedConcreteItem, ResolvedGenericItem, Resolver};
use crate::substitution::SemanticRewriter;
use crate::{ConcreteTraitId, FunctionId, GenericArgumentId, semantic, semantic_object_for_id};

#[derive(Clone, Debug, Hash, PartialEq, Eq, SemanticObject, salsa::SalsaValue, HeapSize)]
pub enum TypeLongId<'db> {
    Concrete(ConcreteTypeId<'db>),
    /// Some expressions might have invalid types during processing, either due to errors or
    /// during inference.
    Tuple(Vec<TypeId<'db>>),
    Snapshot(TypeId<'db>),
    GenericParameter(GenericParamId<'db>),
    Var(TypeVar<'db>),
    /// A deferred concrete integer type. A placeholder produced by numeric literal expressions.
    /// Always satisfies `Drop`, `Copy`, `Destruct`, `PanicDestruct` (via a synthetic generated
    /// impl). Can be unified with any type that accepts numeric literals (felt252, primitive
    /// integers, `NonZero<…>`, bounded ints), and defaults to `felt252` if still unbound at
    /// inference finalization.
    NumericLiteral(TypeVar<'db>),
    Coupon(FunctionId<'db>),
    FixedSizeArray {
        type_id: TypeId<'db>,
        size: ConstValueId<'db>,
    },
    ImplType(ImplTypeId<'db>),
    Closure(ClosureTypeLongId<'db>),
    Missing(#[dont_rewrite] DiagnosticAdded),
}
impl<'db> OptionFrom<TypeLongId<'db>> for ConcreteTypeId<'db> {
    fn option_from(other: TypeLongId<'db>) -> Option<Self> {
        try_extract_matches!(other, TypeLongId::Concrete)
    }
}

define_short_id!(TypeId, TypeLongId<'db>);
semantic_object_for_id!(TypeId, TypeLongId<'a>);
impl<'db> TypeId<'db> {
    pub fn missing(db: &'db dyn Database, diag_added: DiagnosticAdded) -> Self {
        TypeLongId::Missing(diag_added).intern(db)
    }

    pub fn format(&self, db: &dyn Database) -> String {
        self.long(db).format(db)
    }

    /// Returns [Maybe::Err] if the type is [TypeLongId::Missing].
    pub fn check_not_missing(&self, db: &dyn Database) -> Maybe<()> {
        if let TypeLongId::Missing(diag_added) = self.long(db) { Err(*diag_added) } else { Ok(()) }
    }

    /// Returns `true` if the type is [TypeLongId::Missing].
    pub fn is_missing(&self, db: &dyn Database) -> bool {
        self.check_not_missing(db).is_err()
    }

    /// Returns `true` if the type is `()`.
    pub fn is_unit(&self, db: &dyn Database) -> bool {
        matches!(self.long(db), TypeLongId::Tuple(types) if types.is_empty())
    }

    /// Returns the [TypeHead] for a type if available.
    pub fn head(&self, db: &'db dyn Database) -> Option<TypeHead<'db>> {
        self.long(db).head(db)
    }

    /// Returns true if the type does not depend on any generics.
    pub fn is_fully_concrete(&self, db: &dyn Database) -> bool {
        db.priv_type_is_fully_concrete(*self)
    }

    /// Returns true if the type does not contain any inference variables.
    pub fn is_var_free(&self, db: &dyn Database) -> bool {
        db.priv_type_is_var_free(*self)
    }

    /// Returns whether the type is, or transitively contains, a phantom type - i.e. a type with no
    /// runtime representation.
    ///
    /// A type is phantom if it carries the `#[phantom]` attribute (or a phantom attribute declared
    /// by a plugin), or if any of its struct members, enum variants, tuple or fixed-size-array
    /// elements, or its snapshotted type is (transitively) phantom.
    pub fn is_phantom(&self, db: &dyn Database) -> bool {
        #[salsa::tracked(returns(copy), cycle_result=is_phantom_cycle)]
        fn is_phantom_tracked<'db>(db: &'db dyn Database, ty: TypeId<'db>) -> bool {
            ty.long(db).is_phantom(db)
        }
        /// A type that (transitively) contains itself is not made phantom by the cycle - any
        /// phantom is found through the non-cyclic branches, so the cyclic edge contributes
        /// `false`.
        fn is_phantom_cycle<'db>(_db: &'db dyn Database, _id: salsa::Id, _ty: TypeId<'db>) -> bool {
            false
        }
        is_phantom_tracked(db, *self)
    }

    /// Short name of the type argument.
    pub fn short_name(&self, db: &dyn Database) -> String {
        db.priv_type_short_name(*self)
    }

    /// A name of bounded size that distinct types do not share, unlike `short_name` which names
    /// impl parameters by their local names. Memoized.
    pub fn key_name(&self, db: &'db dyn Database) -> &'db str {
        type_key_name(db, *self)
    }
}

/// Query implementation of [TypeId::key_name].
#[salsa::tracked(returns(ref))]
fn type_key_name<'db>(db: &'db dyn Database, ty: TypeId<'db>) -> String {
    match ty.long(db) {
        TypeLongId::Concrete(concrete_type_id) => concrete_key_name(
            db,
            &concrete_type_id.generic_type(db).key_path(db),
            &concrete_type_id.generic_args(db),
        ),
        TypeLongId::Tuple(types) => {
            format!(
                "({})",
                names_hash(|names| types.iter().for_each(|ty| names.add(ty.key_name(db))))
            )
        }
        TypeLongId::Snapshot(ty) => format!("@{}", ty.key_name(db)),
        TypeLongId::GenericParameter(param) => param.key_path(db),
        TypeLongId::FixedSizeArray { type_id, size } => {
            format!("[{}; {}]", type_id.key_name(db), size.key_name(db))
        }
        TypeLongId::ImplType(impl_type) => {
            format!("{}::{}", impl_type.impl_id().key_name(db), impl_type.ty().name(db).long(db))
        }
        TypeLongId::Var(var) | TypeLongId::NumericLiteral(var) => format!("?{}", var.id.0),
        TypeLongId::Coupon(function) => format!("{}::Coupon", function.key_name(db)),
        TypeLongId::Closure(closure) => match closure.parent_function {
            Ok(parent) => format!(
                "{}::{}",
                parent.key_name(db),
                generated_function_path(db, closure.params_location.syntax_node(db))
            ),
            Err(_) => ty.format(db),
        },
        TypeLongId::Missing(_) => ty.format(db),
    }
}
impl<'db> TypeLongId<'db> {
    pub fn format(&self, db: &dyn Database) -> String {
        format!("{:?}", self.debug(db))
    }

    /// Returns the [TypeHead] for a type if available.
    pub fn head(&self, db: &'db dyn Database) -> Option<TypeHead<'db>> {
        Some(match self {
            TypeLongId::Concrete(concrete) => TypeHead::Concrete(concrete.generic_type(db)),
            TypeLongId::Tuple(_) => TypeHead::Tuple,
            TypeLongId::Snapshot(inner) => TypeHead::Snapshot(Box::new(inner.head(db)?)),
            TypeLongId::Coupon(_) => TypeHead::Coupon,
            TypeLongId::FixedSizeArray { .. } => TypeHead::FixedSizeArray,
            TypeLongId::GenericParameter(generic_param_id) => TypeHead::Generic(*generic_param_id),
            TypeLongId::Var(_)
            | TypeLongId::NumericLiteral(_)
            | TypeLongId::Missing(_)
            | TypeLongId::ImplType(_)
            | TypeLongId::Closure(_) => {
                return None;
            }
        })
    }

    /// Returns whether the type is, or transitively contains, a phantom type.
    /// See [TypeId::is_phantom].
    pub fn is_phantom(&self, db: &dyn Database) -> bool {
        match self {
            TypeLongId::Concrete(id) => match id {
                ConcreteTypeId::Struct(id) => {
                    let struct_id = id.struct_id(db);
                    if has_phantom_attribute(db, struct_id.long(db).0.owning_crate(db), struct_id) {
                        return true;
                    }
                    let Ok(members) = db.concrete_struct_members(*id) else {
                        return false;
                    };
                    members.iter().any(|(_, m)| m.ty.is_phantom(db))
                }
                ConcreteTypeId::Enum(id) => {
                    let enum_id = id.enum_id(db);
                    if has_phantom_attribute(db, enum_id.long(db).0.owning_crate(db), enum_id) {
                        return true;
                    }
                    let Ok(variants) = db.concrete_enum_variants(*id) else {
                        return false;
                    };
                    variants.iter().any(|v| v.ty.is_phantom(db))
                }
                ConcreteTypeId::Extern(id) => {
                    let extern_id = id.extern_type_id(db);
                    has_phantom_attribute(db, extern_id.long(db).0.owning_crate(db), extern_id)
                }
            },
            TypeLongId::Tuple(inner) => inner.iter().any(|ty| ty.is_phantom(db)),
            TypeLongId::FixedSizeArray { type_id, .. } => type_id.is_phantom(db),
            TypeLongId::Snapshot(inner) => inner.is_phantom(db),
            TypeLongId::GenericParameter(_)
            | TypeLongId::Var(_)
            | TypeLongId::NumericLiteral(_)
            | TypeLongId::Coupon(_)
            | TypeLongId::ImplType(_)
            | TypeLongId::Missing(_)
            | TypeLongId::Closure(_) => false,
        }
    }

    /// Returns the module id of the given type if applicable.
    pub fn module_id(&self, db: &'db dyn Database) -> Option<ModuleId<'db>> {
        match self {
            TypeLongId::Concrete(concrete) => Some(concrete.generic_type(db).parent_module(db)),
            TypeLongId::Snapshot(ty) => {
                let (_n_snapshots, inner_ty) = peel_snapshots(db, *ty);
                inner_ty.module_id(db)
            }
            TypeLongId::GenericParameter(_) => None,
            TypeLongId::Var(_) => None,
            TypeLongId::NumericLiteral(_) => None,
            TypeLongId::Coupon(function_id) => {
                function_id.get_concrete(db).generic_function.module_id(db)
            }
            TypeLongId::Missing(_) => None,
            TypeLongId::Tuple(_) => Some(db.core_info().tuple_submodule),
            TypeLongId::ImplType(_) => None,
            TypeLongId::FixedSizeArray { .. } => Some(db.core_info().fixed_size_array_submodule),
            TypeLongId::Closure(closure) => {
                if let Ok(function_id) = closure.parent_function {
                    function_id.get_concrete(db).generic_function.module_id(db)
                } else {
                    None
                }
            }
        }
    }

    /// A utility function for extracting the generic parameters arguments from TypeLongId.
    /// Uses memoization via `visited` to avoid re-traversing shared subtypes in DAG structures.
    pub fn extract_generic_params(
        &self,
        db: &'db dyn Database,
        generic_parameters: &mut OrderedHashSet<GenericParamId<'db>>,
        visited: &mut OrderedHashSet<TypeId<'db>>,
    ) -> Maybe<()> {
        match self {
            TypeLongId::Concrete(concrete_type_id) => {
                for garg in concrete_type_id.generic_args(db) {
                    garg.extract_generic_params(db, generic_parameters, visited)?;
                }
            }
            TypeLongId::Tuple(tys) => {
                for ty in tys {
                    ty.extract_generic_params(db, generic_parameters, visited)?
                }
            }
            TypeLongId::Snapshot(ty) => {
                ty.extract_generic_params(db, generic_parameters, visited)?
            }
            TypeLongId::GenericParameter(generic_param) => {
                generic_parameters.insert(*generic_param);
            }
            TypeLongId::Var(_) => {}
            TypeLongId::NumericLiteral(_) => {}
            TypeLongId::Coupon(_) => {}
            TypeLongId::FixedSizeArray { type_id, size } => {
                type_id.extract_generic_params(db, generic_parameters, visited)?;
                size.extract_generic_params(db, generic_parameters, visited)?;
            }
            TypeLongId::ImplType(impl_type_id) => {
                let concrete_trait_id = impl_type_id.impl_id.concrete_trait(db)?;
                for garg in concrete_trait_id.generic_args(db) {
                    garg.extract_generic_params(db, generic_parameters, visited)?;
                }
            }
            TypeLongId::Closure(closure_ty) => {
                for ty in chain!(
                    &closure_ty.param_tys,
                    &closure_ty.captured_types,
                    std::iter::once(&closure_ty.ret_ty)
                ) {
                    ty.extract_generic_params(db, generic_parameters, visited)?
                }
            }
            TypeLongId::Missing(diag_added) => return Err(*diag_added),
        };
        Ok(())
    }
}

impl<'db> TypeId<'db> {
    /// A utility function for extracting the generic parameters arguments from TypeId.
    /// Uses memoization via `visited` to avoid re-traversing shared subtypes in DAG structures.
    pub fn extract_generic_params(
        self,
        db: &'db dyn Database,
        generic_parameters: &mut OrderedHashSet<GenericParamId<'db>>,
        visited: &mut OrderedHashSet<TypeId<'db>>,
    ) -> Maybe<()> {
        if !visited.insert(self) {
            return Ok(());
        }
        self.long(db).extract_generic_params(db, generic_parameters, visited)
    }
}
impl<'db> DebugWithDb<'db> for TypeLongId<'db> {
    type Db = dyn Database;

    fn fmt(&self, f: &mut std::fmt::Formatter<'_>, db: &'db dyn Database) -> std::fmt::Result {
        match self {
            TypeLongId::Concrete(concrete) => write!(f, "{}", concrete.format(db)),
            TypeLongId::Tuple(inner_types) => {
                if inner_types.len() == 1 {
                    write!(f, "({},)", inner_types[0].format(db))
                } else {
                    write!(f, "({})", inner_types.iter().map(|ty| ty.format(db)).format(", "))
                }
            }
            TypeLongId::Snapshot(ty) => write!(f, "@{}", ty.format(db)),
            TypeLongId::GenericParameter(generic_param) => {
                write!(f, "{}", generic_param.name(db).map_or("_", |name| name.long(db)))
            }
            TypeLongId::ImplType(impl_type_id) => {
                write!(
                    f,
                    "{:?}::{}",
                    impl_type_id.impl_id.debug(db),
                    impl_type_id.ty.name(db).long(db)
                )
            }
            TypeLongId::Var(var) => write!(f, "?{}", var.id.0),
            TypeLongId::NumericLiteral(_) => write!(f, "{{numeric}}"),
            TypeLongId::Coupon(function_id) => write!(f, "{}::Coupon", function_id.full_path(db)),
            TypeLongId::Missing(_) => write!(f, "<missing>"),
            TypeLongId::FixedSizeArray { type_id, size } => {
                write!(f, "[{}; {:?}]", type_id.format(db), size.debug(db))
            }
            TypeLongId::Closure(closure) => {
                write!(f, "{:?}", closure.debug(db))
            }
        }
    }
}

/// Head of a type.
///
/// A type that is not one of {generic param, type variable, impl type} has a head, which represents
/// the kind of the root node in its type tree. This is used for caching queries for fast lookups
/// when the type is not completely inferred yet.
#[derive(Clone, Debug, Hash, PartialEq, Eq, salsa::SalsaValue)]
pub enum TypeHead<'db> {
    Concrete(GenericTypeId<'db>),
    Snapshot(Box<TypeHead<'db>>),
    Generic(GenericParamId<'db>),
    Tuple,
    Coupon,
    FixedSizeArray,
}

#[derive(Clone, Debug, Hash, PartialEq, Eq, SemanticObject, salsa::SalsaValue, HeapSize)]
pub enum ConcreteTypeId<'db> {
    Struct(ConcreteStructId<'db>),
    Enum(ConcreteEnumId<'db>),
    Extern(ConcreteExternTypeId<'db>),
}
impl<'db> ConcreteTypeId<'db> {
    pub fn new(
        db: &'db dyn Database,
        generic_ty: GenericTypeId<'db>,
        generic_args: Vec<semantic::GenericArgumentId<'db>>,
    ) -> Self {
        match generic_ty {
            GenericTypeId::Struct(id) => ConcreteTypeId::Struct(
                ConcreteStructLongId { struct_id: id, generic_args }.intern(db),
            ),
            GenericTypeId::Enum(id) => {
                ConcreteTypeId::Enum(ConcreteEnumLongId { enum_id: id, generic_args }.intern(db))
            }
            GenericTypeId::Extern(id) => ConcreteTypeId::Extern(
                ConcreteExternTypeLongId { extern_type_id: id, generic_args }.intern(db),
            ),
        }
    }
    pub fn generic_type(&self, db: &'db dyn Database) -> GenericTypeId<'db> {
        match self {
            ConcreteTypeId::Struct(id) => GenericTypeId::Struct(id.long(db).struct_id),
            ConcreteTypeId::Enum(id) => GenericTypeId::Enum(id.long(db).enum_id),
            ConcreteTypeId::Extern(id) => GenericTypeId::Extern(id.long(db).extern_type_id),
        }
    }
    pub fn generic_args(&self, db: &'db dyn Database) -> Vec<semantic::GenericArgumentId<'db>> {
        match self {
            ConcreteTypeId::Struct(id) => id.long(db).generic_args.clone(),
            ConcreteTypeId::Enum(id) => id.long(db).generic_args.clone(),
            ConcreteTypeId::Extern(id) => id.long(db).generic_args.clone(),
        }
    }
    pub fn format(&self, db: &dyn Database) -> String {
        format!("{:?}", self.debug(db))
    }

    /// Returns whether the type has the `#[must_use]` attribute.
    pub fn is_must_use(&self, db: &dyn Database) -> Maybe<bool> {
        match self {
            ConcreteTypeId::Struct(id) => id.has_attr(db, MUST_USE_ATTR),
            ConcreteTypeId::Enum(id) => id.has_attr(db, MUST_USE_ATTR),
            ConcreteTypeId::Extern(id) => id.has_attr(db, MUST_USE_ATTR),
        }
    }
    /// Returns true if the type does not depend on any generics.
    pub fn is_fully_concrete(&self, db: &dyn Database) -> bool {
        self.generic_args(db)
            .iter()
            .all(|generic_argument_id| generic_argument_id.is_fully_concrete(db))
    }
    /// Returns true if the type does not contain any inference variables.
    pub fn is_var_free(&self, db: &dyn Database) -> bool {
        self.generic_args(db).iter().all(|generic_argument_id| generic_argument_id.is_var_free(db))
    }
}
impl<'db> DebugWithDb<'db> for ConcreteTypeId<'db> {
    type Db = dyn Database;

    fn fmt(&self, f: &mut std::fmt::Formatter<'_>, db: &'db dyn Database) -> std::fmt::Result {
        write!(
            f,
            "{}",
            displayable_concrete(db, &self.generic_type(db).format(db), &self.generic_args(db))
        )
    }
}

#[derive(Clone, Debug, Hash, PartialEq, Eq, SemanticObject, salsa::SalsaValue, HeapSize)]
pub struct ConcreteStructLongId<'db> {
    pub struct_id: StructId<'db>,
    pub generic_args: Vec<semantic::GenericArgumentId<'db>>,
}
define_short_id!(ConcreteStructId, ConcreteStructLongId<'db>);
semantic_object_for_id!(ConcreteStructId, ConcreteStructLongId<'a>);
impl<'db> ConcreteStructId<'db> {
    pub fn struct_id(&self, db: &'db dyn Database) -> StructId<'db> {
        self.long(db).struct_id
    }
}
impl<'db> DebugWithDb<'db> for ConcreteStructLongId<'db> {
    type Db = dyn Database;

    fn fmt(&self, f: &mut std::fmt::Formatter<'_>, db: &'db dyn Database) -> std::fmt::Result {
        write!(f, "{:?}", ConcreteTypeId::Struct(self.clone().intern(db)).debug(db))
    }
}

#[derive(Clone, Debug, Hash, PartialEq, Eq, SemanticObject, salsa::SalsaValue, HeapSize)]
pub struct ConcreteEnumLongId<'db> {
    pub enum_id: EnumId<'db>,
    pub generic_args: Vec<semantic::GenericArgumentId<'db>>,
}
impl<'db> DebugWithDb<'db> for ConcreteEnumLongId<'db> {
    type Db = dyn Database;

    fn fmt(&self, f: &mut std::fmt::Formatter<'_>, db: &'db dyn Database) -> std::fmt::Result {
        write!(f, "{:?}", ConcreteTypeId::Enum(self.clone().intern(db)).debug(db))
    }
}

define_short_id!(ConcreteEnumId, ConcreteEnumLongId<'db>);
semantic_object_for_id!(ConcreteEnumId, ConcreteEnumLongId<'a>);
impl<'db> ConcreteEnumId<'db> {
    pub fn enum_id(&self, db: &'db dyn Database) -> EnumId<'db> {
        self.long(db).enum_id
    }
}

#[derive(Clone, Debug, Hash, PartialEq, Eq, SemanticObject, salsa::SalsaValue, HeapSize)]
pub struct ConcreteExternTypeLongId<'db> {
    pub extern_type_id: ExternTypeId<'db>,
    pub generic_args: Vec<semantic::GenericArgumentId<'db>>,
}
define_short_id!(ConcreteExternTypeId, ConcreteExternTypeLongId<'db>);
semantic_object_for_id!(ConcreteExternTypeId, ConcreteExternTypeLongId<'a>);
impl<'db> ConcreteExternTypeId<'db> {
    pub fn extern_type_id(&self, db: &'db dyn Database) -> ExternTypeId<'db> {
        self.long(db).extern_type_id
    }
}

/// A type id of a closure function.
#[derive(Clone, Debug, Hash, PartialEq, Eq, SemanticObject, salsa::SalsaValue, HeapSize)]
pub struct ClosureTypeLongId<'db> {
    pub param_tys: Vec<TypeId<'db>>,
    pub ret_ty: TypeId<'db>,
    /// The set of types captured by the closure, this field is used to determined if the
    /// closure has Drop, Destruct or PanicDestruct.
    /// A vector as the fields needs to be hashable.
    pub captured_types: Vec<TypeId<'db>>,
    /// The parent function of the closure or an error.
    pub parent_function: Maybe<FunctionId<'db>>,
    /// Every closure has a unique type that is based on the stable location of its params.
    #[dont_rewrite]
    pub params_location: StableLocation<'db>,
}

impl<'db> DebugWithDb<'db> for ClosureTypeLongId<'db> {
    type Db = dyn Database;

    fn fmt(&self, f: &mut std::fmt::Formatter<'_>, db: &'db dyn Database) -> std::fmt::Result {
        let path = generated_function_path(db, self.params_location.syntax_node(db));
        if let Ok(parent_function) = self.parent_function {
            return write!(f, "{:?}::{path}", parent_function.debug(db));
        }
        // The parent function is unknown, and a diagnostic was already reported for it - name the
        // closure by its location, which is unique.
        write!(f, "<{:?}>::{path}", self.params_location.debug(db))
    }
}

/// An impl item of kind type.
#[derive(Copy, Clone, Debug, Hash, PartialEq, Eq, SemanticObject, HeapSize, salsa::SalsaValue)]
pub struct ImplTypeId<'db> {
    /// The impl the item type is in.
    impl_id: ImplId<'db>,
    /// The trait type this impl type "implements".
    ty: TraitTypeId<'db>,
}
impl<'db> ImplTypeId<'db> {
    /// Creates a new impl type id. For an impl type of a concrete impl, asserts that the trait
    /// type belongs to the same trait that the impl implements (panics if not).
    pub fn new(impl_id: ImplId<'db>, ty: TraitTypeId<'db>, db: &'db dyn Database) -> Self {
        if let crate::items::imp::ImplLongId::Concrete(concrete_impl) = impl_id.long(db) {
            let impl_def_id = concrete_impl.impl_def_id(db);
            assert_eq!(Ok(ty.trait_id(db)), db.impl_def_trait(impl_def_id));
        }

        ImplTypeId { impl_id, ty }
    }
    pub fn impl_id(&self) -> ImplId<'db> {
        self.impl_id
    }
    pub fn ty(&self) -> TraitTypeId<'db> {
        self.ty
    }
    pub fn format(&self, db: &dyn Database) -> String {
        format!("{}::{}", self.impl_id.name(db), self.ty.name(db).long(db))
    }
}
impl<'db> DebugWithDb<'db> for ImplTypeId<'db> {
    type Db = dyn Database;

    fn fmt(&self, f: &mut std::fmt::Formatter<'_>, db: &'db dyn Database) -> std::fmt::Result {
        write!(f, "{}", self.format(db))
    }
}

// TODO(spapini): add a query wrapper.
/// Resolves a type given a module and a path. Used for resolving from non-statement context.
pub fn resolve_type<'db>(
    db: &'db dyn Database,
    diagnostics: &mut SemanticDiagnostics<'db>,
    resolver: &mut Resolver<'db>,
    ty_syntax: &ast::Expr<'db>,
) -> TypeId<'db> {
    resolve_type_ex(db, diagnostics, resolver, ty_syntax, ResolutionContext::Default)
}
/// Resolves a type given a module and a path. Allows defining a resolution context.
pub fn resolve_type_ex<'db>(
    db: &'db dyn Database,
    diagnostics: &mut SemanticDiagnostics<'db>,
    resolver: &mut Resolver<'db>,
    ty_syntax: &ast::Expr<'db>,
    ctx: ResolutionContext<'db, '_>,
) -> TypeId<'db> {
    maybe_resolve_type(db, diagnostics, resolver, ty_syntax, ctx)
        .unwrap_or_else(|diag_added| TypeId::missing(db, diag_added))
}
fn maybe_resolve_type<'db>(
    db: &'db dyn Database,
    diagnostics: &mut SemanticDiagnostics<'db>,
    resolver: &mut Resolver<'db>,
    ty_syntax: &ast::Expr<'db>,
    mut ctx: ResolutionContext<'db, '_>,
) -> Maybe<TypeId<'db>> {
    Ok(match ty_syntax {
        ast::Expr::Underscore(underscore) => {
            resolver.inference().new_type_var(Some(underscore.stable_ptr(db).untyped()))
        }
        ast::Expr::Path(path) => {
            match resolver.resolve_concrete_path_ex(
                diagnostics,
                path,
                NotFoundItemType::Type,
                ctx,
            )? {
                ResolvedConcreteItem::Type(ty) => ty,
                _ => {
                    return Err(diagnostics.report(path.stable_ptr(db), NotAType));
                }
            }
        }
        ast::Expr::Parenthesized(expr_syntax) => {
            resolve_type_ex(db, diagnostics, resolver, &expr_syntax.expr(db), ctx)
        }
        ast::Expr::Tuple(tuple_syntax) => {
            let sub_tys = tuple_syntax
                .expressions(db)
                .elements(db)
                .map(|subexpr_syntax| {
                    resolve_type_ex(
                        db,
                        diagnostics,
                        resolver,
                        &subexpr_syntax,
                        match ctx {
                            ResolutionContext::Default => ResolutionContext::Default,
                            ResolutionContext::ModuleItem(id) => ResolutionContext::ModuleItem(id),
                            ResolutionContext::Statement(ref mut env) => {
                                ResolutionContext::Statement(env)
                            }
                        },
                    )
                })
                .collect();
            TypeLongId::Tuple(sub_tys).intern(db)
        }
        ast::Expr::Unary(unary_syntax)
            if matches!(unary_syntax.op(db), ast::UnaryOperator::At(_)) =>
        {
            let ty = resolve_type_ex(db, diagnostics, resolver, &unary_syntax.expr(db), ctx);
            TypeLongId::Snapshot(ty).intern(db)
        }
        // TODO(TomerStarkware): make sure this is unreachable.
        ast::Expr::Unary(unary_syntax)
            if matches!(unary_syntax.op(db), ast::UnaryOperator::Desnap(_)) =>
        {
            let ty = resolve_type_ex(db, diagnostics, resolver, &unary_syntax.expr(db), ctx);
            if let Some(desnapped_ty) = try_extract_matches!(ty.long(db), TypeLongId::Snapshot) {
                *desnapped_ty
            } else {
                return Err(diagnostics.report(ty_syntax.stable_ptr(db), DerefNonRef { ty }));
            }
        }
        ast::Expr::Unary(unary_syntax)
            if matches!(unary_syntax.op(db), ast::UnaryOperator::Reference(_)) =>
        {
            if !are_repr_ptrs_enabled(db, resolver.module_id) {
                return Err(diagnostics.report(ty_syntax.stable_ptr(db), ReprPtrsDisabled));
            }
            let inner_ty = resolve_type_ex(db, diagnostics, resolver, &unary_syntax.expr(db), ctx);
            let snapshot_ty = TypeLongId::Snapshot(inner_ty).intern(db);
            core_box_ty(db, snapshot_ty)
        }
        ast::Expr::FixedSizeArray(array_syntax) => {
            let Ok(ty) = &array_syntax.exprs(db).elements(db).exactly_one() else {
                return Err(
                    diagnostics.report(ty_syntax.stable_ptr(db), FixedSizeArrayTypeNonSingleType)
                );
            };
            let ty = resolve_type_ex(db, diagnostics, resolver, ty, ctx);
            let Some(size) =
                extract_fixed_size_array_size(db, diagnostics, array_syntax, resolver)?
            else {
                return Err(
                    diagnostics.report(ty_syntax.stable_ptr(db), FixedSizeArrayTypeEmptySize)
                );
            };
            if let Some(size_int) = size.to_int(db) {
                verify_fixed_size_array_size(db, diagnostics, size_int, array_syntax)?;
            }
            TypeLongId::FixedSizeArray { type_id: ty, size }.intern(db)
        }
        _ => {
            return Err(diagnostics.report(ty_syntax.stable_ptr(db), UnknownType));
        }
    })
}

/// A generic argument which is not fully inferred. Used to avoid cycles in the inference.
#[derive(Clone, Debug, PartialEq, Eq, salsa::SalsaValue)]
pub enum ShallowGenericArg<'db> {
    /// The generic argument is a generic parameter.
    GenericParameter(GenericParamId<'db>),
    /// The generic argument is a generic type.
    GenericType(GenericTypeId<'db>),
    Snapshot(Box<ShallowGenericArg<'db>>),
    Tuple,
    FixedSizeArray,
}

impl<'db> ShallowGenericArg<'db> {
    /// Returns the module id of the shallow generic argument.
    pub fn module_id(&self, db: &'db dyn Database) -> Option<ModuleId<'db>> {
        match self {
            ShallowGenericArg::GenericParameter(_) => None,
            ShallowGenericArg::GenericType(ty) => Some(ty.parent_module(db)),
            ShallowGenericArg::Snapshot(inner) => inner.module_id(db),
            ShallowGenericArg::Tuple => TypeLongId::Tuple(vec![]).module_id(db),
            ShallowGenericArg::FixedSizeArray => TypeLongId::FixedSizeArray {
                type_id: unit_ty(db),
                size: ConstValue::Struct(vec![], unit_ty(db)).intern(db),
            }
            .module_id(db),
        }
    }
    pub fn head(&self) -> TypeHead<'db> {
        match self {
            ShallowGenericArg::GenericParameter(param) => TypeHead::Generic(*param),
            ShallowGenericArg::GenericType(ty) => TypeHead::Concrete(*ty),
            ShallowGenericArg::Snapshot(inner) => TypeHead::Snapshot(Box::new(inner.head())),
            ShallowGenericArg::Tuple => TypeHead::Tuple,
            ShallowGenericArg::FixedSizeArray => TypeHead::FixedSizeArray,
        }
    }
}
/// Resolves a shallow generic argument from a syntax node.
pub fn maybe_resolve_shallow_generic_arg_type<'db>(
    db: &'db dyn Database,
    diagnostics: &mut SemanticDiagnostics<'db>,
    resolver: &mut Resolver<'db>,
    ty_syntax: &ast::Expr<'db>,
) -> Option<ShallowGenericArg<'db>> {
    Some(match ty_syntax {
        ast::Expr::Path(path) => {
            if let [PathSegment::Simple(path)] =
                path.segments(db).elements(db).collect_vec().as_slice()
                && let Some(ResolvedConcreteItem::Type(ty)) =
                    resolver.determine_base_item_in_local_scope(&path.ident(db))
            {
                let param = extract_matches!(ty.long(db), TypeLongId::GenericParameter);
                return Some(ShallowGenericArg::GenericParameter(*param));
            }

            match resolver
                .resolve_generic_path_with_args(
                    diagnostics,
                    path,
                    NotFoundItemType::Type,
                    ResolutionContext::Default,
                )
                .ok()?
            {
                ResolvedGenericItem::GenericType(ty) => ShallowGenericArg::GenericType(ty),
                _ => {
                    return None;
                }
            }
        }
        ast::Expr::Parenthesized(expr_syntax) => maybe_resolve_shallow_generic_arg_type(
            db,
            diagnostics,
            resolver,
            &expr_syntax.expr(db),
        )?,
        ast::Expr::Tuple(_) => ShallowGenericArg::Tuple,
        ast::Expr::Unary(unary_syntax)
            if matches!(unary_syntax.op(db), ast::UnaryOperator::At(_)) =>
        {
            ShallowGenericArg::Snapshot(Box::new(maybe_resolve_shallow_generic_arg_type(
                db,
                diagnostics,
                resolver,
                &unary_syntax.expr(db),
            )?))
        }
        ast::Expr::Unary(unary_syntax)
            if matches!(unary_syntax.op(db), ast::UnaryOperator::Desnap(_)) =>
        {
            maybe_resolve_shallow_generic_arg_type(
                db,
                diagnostics,
                resolver,
                &unary_syntax.expr(db),
            )?
        }
        ast::Expr::FixedSizeArray(_) => ShallowGenericArg::FixedSizeArray,
        _ => {
            return None;
        }
    })
}

/// Extracts the size of a fixed size array, or none if the size is missing. Reports an error if the
/// size is not a numeric literal.
pub fn extract_fixed_size_array_size<'db>(
    db: &'db dyn Database,
    diagnostics: &mut SemanticDiagnostics<'db>,
    syntax: &ast::ExprFixedSizeArray<'db>,
    resolver: &mut Resolver<'db>,
) -> Maybe<Option<ConstValueId<'db>>> {
    match syntax.size(db) {
        ast::OptionFixedSizeArraySize::FixedSizeArraySize(size_clause) => {
            let mut ctx = ComputationContext::new_global(db, diagnostics, resolver);
            let size_expr_syntax = size_clause.size(db);
            let size = compute_expr_semantic(&mut ctx, &size_expr_syntax);
            let const_value = resolve_const_expr_and_evaluate(
                db,
                &mut ctx,
                &size,
                size_expr_syntax.stable_ptr(db).untyped(),
                get_usize_ty(db),
                false,
            );
            if matches!(
                const_value.long(db),
                ConstValue::Int(_, _) | ConstValue::Generic(_) | ConstValue::ImplConstant(_)
            ) {
                Ok(Some(const_value))
            } else {
                Err(diagnostics.report(syntax.stable_ptr(db), FixedSizeArrayNonNumericSize))
            }
        }
        ast::OptionFixedSizeArraySize::Empty(_) => Ok(None),
    }
}

/// Verifies that a given fixed size array size is within limits, and adds a diagnostic if not.
pub fn verify_fixed_size_array_size<'db>(
    db: &'db dyn Database,
    diagnostics: &mut SemanticDiagnostics<'db>,
    size: &BigInt,
    syntax: &ast::ExprFixedSizeArray<'db>,
) -> Maybe<()> {
    if size > &BigInt::from(i16::MAX) {
        return Err(diagnostics.report(syntax.stable_ptr(db), FixedSizeArraySizeTooBig));
    }
    Ok(())
}

#[derive(Clone, Debug, PartialEq, Eq, salsa::SalsaValue)]
pub struct TypeInfo<'db> {
    pub droppable: Result<ImplId<'db>, InferenceError<'db>>,
    pub copyable: Result<ImplId<'db>, InferenceError<'db>>,
    pub destruct_impl: Result<ImplId<'db>, InferenceError<'db>>,
    pub panic_destruct_impl: Result<ImplId<'db>, InferenceError<'db>>,
}

/// Checks if there is at least one impl that can be inferred for a specific concrete trait.
pub fn get_impl_at_context<'db>(
    db: &'db dyn Database,
    lookup_context: ImplLookupContextId<'db>,
    concrete_trait_id: ConcreteTraitId<'db>,
    stable_ptr: Option<SyntaxStablePtrId<'db>>,
) -> Result<ImplId<'db>, InferenceError<'db>> {
    let constrains =
        db.generic_params_type_constraints(lookup_context.long(db).generic_params.clone());
    if constrains.is_empty() && concrete_trait_id.is_var_free(db) {
        return solve_concrete_trait_no_constraints(db, lookup_context, concrete_trait_id);
    }
    let mut inference_data = InferenceData::new(InferenceId::NoContext);
    let mut inference = inference_data.inference(db);
    inference.conform_generic_params_type_constraints(constrains);
    // It's ok to consume the errors without reporting as this is a helper function meant to find an
    // impl and return it, but it's ok if the impl can't be found.
    let impl_id = inference.new_impl_var(concrete_trait_id, stable_ptr, lookup_context);
    if let Err(err_set) = inference.finalize_without_reporting() {
        return Err(inference
            .consume_error_without_reporting(err_set)
            .expect("Error couldn't be already consumed"));
    };
    Ok(inference.rewrite(impl_id).no_err())
}

/// Implementation of [TypesSemantic::single_value_type].
fn single_value_type(db: &dyn Database, ty: TypeId<'_>) -> Maybe<bool> {
    Ok(match ty.long(db) {
        TypeLongId::Concrete(concrete_type_id) => match concrete_type_id {
            ConcreteTypeId::Struct(id) => {
                for member in db.struct_members(id.struct_id(db))?.values() {
                    if !db.single_value_type(member.ty)? {
                        return Ok(false);
                    }
                }
                true
            }
            ConcreteTypeId::Enum(id) => {
                let variants = db.enum_variants(id.enum_id(db))?;
                if variants.len() != 1 {
                    return Ok(false);
                }

                db.single_value_type(
                    db.variant_semantic(id.enum_id(db), *variants.values().next().unwrap())?.ty,
                )?
            }
            ConcreteTypeId::Extern(_) => false,
        },
        TypeLongId::Tuple(types) => {
            for ty in types {
                if !db.single_value_type(*ty)? {
                    return Ok(false);
                }
            }
            true
        }
        TypeLongId::Snapshot(ty) => db.single_value_type(*ty)?,
        TypeLongId::GenericParameter(_)
        | TypeLongId::Var(_)
        | TypeLongId::NumericLiteral(_)
        | TypeLongId::Missing(_)
        | TypeLongId::Coupon(_)
        | TypeLongId::ImplType(_)
        | TypeLongId::Closure(_) => false,
        TypeLongId::FixedSizeArray { type_id, size } => {
            db.single_value_type(*type_id)?
                || matches!(size.long(db),
                            ConstValue::Int(value, _) if value.is_zero())
        }
    })
}

/// Query implementation of [TypesSemantic::single_value_type].
#[salsa::tracked(returns(copy))]
fn single_value_type_tracked<'db>(db: &'db dyn Database, ty: TypeId<'db>) -> Maybe<bool> {
    single_value_type(db, ty)
}

/// Adds diagnostics for a type used as a value - in a parameter, return type, or expression.
///
/// Rejects a phantom type, which has no runtime representation, and an array whose element cannot
/// be instantiated. Both are faults of this use rather than of the type.
///
/// An infinitely-sized type is deliberately not reported here: the cycle is closed by a struct
/// member or an enum variant, and [add_type_based_diagnostics] already reports it there. Repeating
/// it at every use names a location the author cannot act on, and one broken type would otherwise
/// produce a diagnostic per parameter, return type and expression mentioning it.
pub fn add_value_type_based_diagnostics<'db>(
    db: &'db dyn Database,
    diagnostics: &mut SemanticDiagnostics<'db>,
    ty: TypeId<'db>,
    stable_ptr: impl Into<SyntaxStablePtrId<'db>> + Copy,
) {
    if ty.is_phantom(db) {
        diagnostics.report(stable_ptr, InstancesOfPhantomTypes);
    } else if let Some(violation) = array_element_violation(db, ty) {
        diagnostics.report(stable_ptr, violation.to_kind());
    } else if let Some(CircuitInputIndexViolation { expected, actual }) =
        circuit_input_index_violation(db, ty)
    {
        diagnostics.report(stable_ptr, CircuitInputIndicesNotContiguous { expected, actual });
    }
}

/// Adds diagnostics for a type in a definition - a struct member or an enum variant.
///
/// This is where an infinitely-sized type is reported, as the member being checked is the one
/// closing the cycle. A phantom type is allowed here, and so is not rejected; a value position
/// should use [add_value_type_based_diagnostics] instead.
pub fn add_type_based_diagnostics<'db>(
    db: &'db dyn Database,
    diagnostics: &mut SemanticDiagnostics<'db>,
    ty: TypeId<'db>,
    stable_ptr: impl Into<SyntaxStablePtrId<'db>> + Copy,
) {
    if !ty.is_phantom(db) && db.type_size_info(ty) == Ok(TypeSizeInformation::Infinite) {
        diagnostics.report(stable_ptr, InfiniteSizeType(ty));
    }
    if let Some(violation) = array_element_violation(db, ty) {
        diagnostics.report(stable_ptr, violation.to_kind());
    }
}

/// A reason a type cannot be used as a value: it (transitively) contains an array whose element
/// type cannot be instantiated.
#[derive(Clone, Debug, PartialEq, Eq, salsa::SalsaValue)]
enum ArrayElementViolation<'db> {
    /// An array of a phantom element.
    Phantom,
    /// An array of a zero-sized element (carries the element type, for the diagnostic).
    ZeroSized(TypeId<'db>),
}
impl<'db> ArrayElementViolation<'db> {
    /// The diagnostic kind reported for this violation.
    fn to_kind(&self) -> SemanticDiagnosticKind<'db> {
        match self {
            Self::Phantom => InstancesOfPhantomTypes,
            Self::ZeroSized(ty) => ArrayOfZeroSizedElements(*ty),
        }
    }
}

/// Whether `ty` (transitively) contains an array whose element type cannot be instantiated - a
/// phantom or zero-sized element - and so cannot be used as a value, e.g. `Span<Ph>` or
/// `Span<[(); 0]>` (which nest `Array<...>`). Memoized.
///
/// A phantom type is reported on its own (see [add_value_type_based_diagnostics] for a value, or
/// the `NonPhantomTypeContainingPhantomType` check for a definition), so it is not descended into.
/// Only concrete types are searched; a generic parameter is assumed instantiable, so a generic
/// `Array<T>` is only diagnosed once `T` is concretely disallowed.
#[salsa::tracked(returns(clone), cycle_result=array_element_violation_cycle)]
fn array_element_violation<'db>(
    db: &'db dyn Database,
    ty: TypeId<'db>,
) -> Option<ArrayElementViolation<'db>> {
    if ty.is_phantom(db) {
        return None;
    }
    array_element_deps_or_issue(db, ty, |dep| array_element_violation(db, dep))
}

/// Cycle handling for [array_element_violation], hit when a type is recursive through an array
/// element (e.g. `Array<Self>`).
///
/// Implements the same logic as [array_element_violation], but iteratively over an explicit
/// work-stack with a visited set so it never re-enters the query. Recursing back into the query
/// mid-cycle would let salsa cache a false negative for whichever participant is computed first -
/// its violation may be reachable only through the rest of the cycle.
fn array_element_violation_cycle<'db>(
    db: &'db dyn Database,
    _id: salsa::Id,
    ty: TypeId<'db>,
) -> Option<ArrayElementViolation<'db>> {
    let mut visited: OrderedHashSet<TypeId<'db>> = OrderedHashSet::default();
    let mut stack = vec![ty];
    while let Some(ty) = stack.pop() {
        if ty.is_phantom(db) || !visited.insert(ty) {
            continue;
        }
        if let Some(violation) = array_element_deps_or_issue(db, ty, |dep| {
            stack.push(dep);
            None
        }) {
            return Some(violation);
        }
    }
    None
}

/// Searches `ty` for a bad array element. An array's element is checked directly (phantom or
/// zero-sized); every component to search recursively - struct members, enum variants, tuple /
/// snapshot / fixed-size-array / closure-capture components, the type wrapped by a `Box` /
/// `Nullable`, and an array's (otherwise valid) element - is passed to `on_dep`. Returns the first
/// violation found.
fn array_element_deps_or_issue<'db>(
    db: &'db dyn Database,
    ty: TypeId<'db>,
    mut on_dep: impl FnMut(TypeId<'db>) -> Option<ArrayElementViolation<'db>>,
) -> Option<ArrayElementViolation<'db>> {
    match ty.long(db) {
        TypeLongId::Concrete(ConcreteTypeId::Extern(extrn)) => {
            let ConcreteExternTypeLongId { extern_type_id, generic_args } = extrn.long(db);
            match (extern_type_id.name(db).long(db).as_str(), &generic_args[..]) {
                ("Array", [GenericArgumentId::Type(arg_ty)]) => {
                    if arg_ty.is_phantom(db) {
                        Some(ArrayElementViolation::Phantom)
                    } else if db.type_size_info(*arg_ty) == Ok(TypeSizeInformation::ZeroSized) {
                        Some(ArrayElementViolation::ZeroSized(*arg_ty))
                    } else {
                        on_dep(*arg_ty)
                    }
                }
                ("Box" | "Nullable", [GenericArgumentId::Type(arg_ty)]) => on_dep(*arg_ty),
                _ => None,
            }
        }
        TypeLongId::Concrete(ConcreteTypeId::Struct(id)) => {
            db.concrete_struct_members(*id).ok()?.iter().find_map(|(_, member)| on_dep(member.ty))
        }
        TypeLongId::Concrete(ConcreteTypeId::Enum(id)) => {
            db.concrete_enum_variants(*id).ok()?.iter().find_map(|variant| on_dep(variant.ty))
        }
        TypeLongId::Tuple(types) => types.iter().find_map(|ty| on_dep(*ty)),
        TypeLongId::Snapshot(inner) => on_dep(*inner),
        TypeLongId::FixedSizeArray { type_id, .. } => on_dep(*type_id),
        TypeLongId::Closure(closure) => closure.captured_types.iter().find_map(|ty| on_dep(*ty)),
        TypeLongId::GenericParameter(_)
        | TypeLongId::Var(_)
        | TypeLongId::NumericLiteral(_)
        | TypeLongId::Coupon(_)
        | TypeLongId::ImplType(_)
        | TypeLongId::Missing(_) => None,
    }
}

/// Whether `item`, defined in `crate_id`, is declared as a phantom type.
fn has_phantom_attribute<'db>(
    db: &'db dyn Database,
    crate_id: CrateId<'db>,
    item: impl SemanticQueryAttrs<'db>,
) -> bool {
    db.declared_phantom_type_attributes(crate_id)
        .iter()
        .any(|attr| item.has_attr(db, attr.long(db)).unwrap_or_default())
}

/// The member types (or variant types, for an enum) through which `generic_type` contains
/// ever-growing instantiations of itself, e.g. the type of `inner` in:
/// ```cairo
/// struct Wrap<T> {
///     inner: Option<Box<Wrap<(T, T)>>>,
/// }
/// ```
/// Instantiating such a type requires infinitely many concrete types (`Wrap<felt252>`,
/// `Wrap<(felt252, felt252)>`, ...), so it can never be compiled, and walking its members would
/// never end. Unlike an infinitely-sized type, it is not caught by salsa's cycle handling, since no
/// concrete type repeats.
///
/// Found on the generic definitions, without instantiating anything: `T` flows into a type
/// parameter `U` if some member mentions `T` in the argument given to `U`, and grows on the way if
/// the argument is more than just `T`. There are infinitely many instantiations exactly when some
/// parameter flows back into itself while growing. Associated types are opaque, as they may resolve
/// to a smaller type. Phantom types are never instantiated, so nothing flows through them.
///
/// An argument is only looked into if the parameter it is given to is held by some member, as the
/// walks over the members do. This accepts `struct A<T> { x: Unused<A<(T, T)>> }`, and avoids
/// reading, and so possibly closing a query cycle with, a definition that no walk would read.
pub fn growing_member_types<'db>(
    db: &'db dyn Database,
    generic_type: GenericTypeId<'db>,
) -> &'db OrderedHashSet<TypeId<'db>> {
    growing_member_types_tracked(db, (), generic_type)
}

/// Query implementation of [growing_member_types].
#[salsa::tracked(returns(ref))]
fn growing_member_types_tracked<'db>(
    db: &'db dyn Database,
    _tracked: Tracked,
    generic_type: GenericTypeId<'db>,
) -> OrderedHashSet<TypeId<'db>> {
    let flows = &ParamFlowCollector::collect(db, generic_type);
    let params = db.generic_type_generic_params(generic_type).unwrap_or_default();
    params
        .iter()
        .flat_map(|param| {
            let param = param.id();
            flows.from(param).filter(move |flow| flows.returns_grown(param, flow))
        })
        .map(|flow| flow.member_ty)
        .collect()
}

/// A type parameter being passed on to a type parameter of a struct or an enum. See
/// [growing_member_types].
struct TypeParamFlow<'db> {
    /// The type of the member the flow is through.
    member_ty: TypeId<'db>,
    /// The parameter flowed into.
    to: GenericParamId<'db>,
    /// Whether the argument is larger than the parameter it mentions.
    grows: bool,
}

/// The flows out of each type parameter. See [growing_member_types].
#[derive(Default)]
struct ParamFlows<'db>(OrderedHashMap<GenericParamId<'db>, Vec<TypeParamFlow<'db>>>);
impl<'db> ParamFlows<'db> {
    /// The flows out of `param`.
    fn from(&self, param: GenericParamId<'db>) -> impl Iterator<Item = &TypeParamFlow<'db>> {
        self.0.get(&param).into_iter().flatten()
    }

    /// Whether `param` flows back into itself through `first`, having grown on the way.
    fn returns_grown(&self, param: GenericParamId<'db>, first: &TypeParamFlow<'db>) -> bool {
        // Each state is a parameter reached, and whether it has grown so far.
        let mut visited = OrderedHashSet::<(GenericParamId<'db>, bool)>::default();
        let mut pending = vec![(first.to, first.grows)];
        while let Some((reached, grown)) = pending.pop() {
            if (reached, grown) == (param, true) {
                return true;
            }
            if visited.insert((reached, grown)) {
                pending.extend(self.from(reached).map(|next| (next.to, grown || next.grows)));
            }
        }
        false
    }
}

/// Collects the [ParamFlows] of a generic type, by walking its member types, and those of the
/// structs and enums they reach.
struct ParamFlowCollector<'db> {
    db: &'db dyn Database,
    flows: ParamFlows<'db>,
    /// The parameters that some member holds a value of. Only the arguments given to these are
    /// walked into.
    held_params: OrderedHashSet<GenericParamId<'db>>,
    /// The type arguments given to each parameter, with the member type they are given in.
    args: OrderedHashMap<GenericParamId<'db>, Vec<(TypeId<'db>, TypeId<'db>)>>,
    /// The structs and enums whose members were already added to the walk.
    visited_types: OrderedHashSet<GenericTypeId<'db>>,
    /// The types to walk, each with the member type it is found in.
    pending: Vec<(TypeId<'db>, TypeId<'db>)>,
    visited: OrderedHashSet<(TypeId<'db>, TypeId<'db>)>,
}
impl<'db> ParamFlowCollector<'db> {
    fn collect(db: &'db dyn Database, generic_type: GenericTypeId<'db>) -> ParamFlows<'db> {
        let mut collector = Self {
            db,
            flows: ParamFlows::default(),
            held_params: Default::default(),
            args: Default::default(),
            visited_types: Default::default(),
            pending: vec![],
            visited: Default::default(),
        };
        collector.add_members(generic_type);
        while let Some((member_ty, ty)) = collector.pending.pop() {
            if collector.visited.insert((member_ty, ty)) {
                collector.visit(member_ty, ty);
            }
        }
        collector.flows
    }

    /// Adds the member types of `generic_type` to the walk, if not added already.
    fn add_members(&mut self, generic_type: GenericTypeId<'db>) {
        if self.visited_types.insert(generic_type) {
            let members = generic_member_types(self.db, generic_type).unwrap_or_default();
            self.pending.extend(members.into_iter().map(|member_ty| (member_ty, member_ty)));
        }
    }

    /// Visits `ty`, found in the member of type `member_ty`.
    fn visit(&mut self, member_ty: TypeId<'db>, ty: TypeId<'db>) {
        let db = self.db;
        match ty.long(db) {
            TypeLongId::GenericParameter(param) => self.hold(*param),
            TypeLongId::Concrete(ConcreteTypeId::Extern(id)) => self.pending.extend(
                id.long(db)
                    .generic_args
                    .iter()
                    .filter_map(|arg| try_extract_matches!(arg, GenericArgumentId::Type))
                    .map(|arg| (member_ty, *arg)),
            ),
            TypeLongId::Concrete(concrete_type) => self.visit_concrete(member_ty, concrete_type),
            TypeLongId::Tuple(types) => {
                self.pending.extend(types.iter().map(|ty| (member_ty, *ty)))
            }
            TypeLongId::Snapshot(inner) => self.pending.push((member_ty, *inner)),
            TypeLongId::FixedSizeArray { type_id, .. } => self.pending.push((member_ty, *type_id)),
            _ => {}
        }
    }

    /// Records the flows into the parameters of a struct or an enum, and walks into its members if
    /// any parameter flows into it.
    fn visit_concrete(&mut self, member_ty: TypeId<'db>, concrete_type: &ConcreteTypeId<'db>) {
        let db = self.db;
        let generic_type = concrete_type.generic_type(db);
        let params = db.generic_type_generic_params(generic_type).unwrap_or_default();
        let mut has_flows = false;
        for (param, arg) in params.iter().zip(concrete_type.generic_args(db)) {
            let to = param.id();
            for (from, grows) in mentioned_params(db, arg) {
                has_flows = true;
                self.flows.0.entry(from).or_default().push(TypeParamFlow { member_ty, to, grows });
            }
            if let GenericArgumentId::Type(arg_ty) = arg {
                self.args.entry(to).or_default().push((member_ty, arg_ty));
                if self.held_params.contains(&to) {
                    self.pending.push((member_ty, arg_ty));
                }
            }
        }
        if has_flows {
            self.add_members(generic_type);
        }
    }

    /// Marks `param` as held by a member, and walks into the arguments given to it.
    fn hold(&mut self, param: GenericParamId<'db>) {
        if self.held_params.insert(param) {
            self.pending.extend(self.args.get(&param).into_iter().flatten().copied());
        }
    }
}

/// Returns the generic parameters mentioned in `arg`, and whether `arg` is larger than each.
fn mentioned_params<'db>(
    db: &'db dyn Database,
    arg: GenericArgumentId<'db>,
) -> Vec<(GenericParamId<'db>, bool)> {
    let mut res = vec![];
    let mut visited = OrderedHashSet::<GenericArgumentId<'db>>::default();
    let mut pending = vec![arg];
    while let Some(current) = pending.pop() {
        if !visited.insert(current) {
            continue;
        }
        match current {
            GenericArgumentId::Type(ty) => match ty.long(db) {
                TypeLongId::GenericParameter(param) => res.push((*param, current != arg)),
                TypeLongId::Concrete(concrete) => pending.extend(concrete.generic_args(db)),
                TypeLongId::Tuple(inner) => {
                    pending.extend(inner.iter().copied().map(GenericArgumentId::Type))
                }
                TypeLongId::Snapshot(inner) => pending.push(GenericArgumentId::Type(*inner)),
                TypeLongId::FixedSizeArray { type_id, .. } => {
                    pending.push(GenericArgumentId::Type(*type_id))
                }
                TypeLongId::Coupon(function) => {
                    pending.extend(function.get_concrete(db).generic_args.iter().copied())
                }
                _ => {}
            },
            GenericArgumentId::Impl(impl_id) => match impl_id.long(db) {
                ImplLongId::GenericParameter(param) => res.push((*param, current != arg)),
                ImplLongId::Concrete(concrete) => {
                    pending.extend(concrete.long(db).generic_args.iter().copied())
                }
                _ => {}
            },
            GenericArgumentId::Constant(_) | GenericArgumentId::NegImpl(_) => {}
        }
    }
    res
}

/// Returns the types of the members of a struct, or of the variants of an enum, as written in the
/// definition. Extern types have none, and those of a type declared as phantom are ignored.
fn generic_member_types<'db>(
    db: &'db dyn Database,
    generic_type: GenericTypeId<'db>,
) -> Maybe<Vec<TypeId<'db>>> {
    let crate_id = generic_type.parent_module(db).owning_crate(db);
    match generic_type {
        GenericTypeId::Struct(id) if has_phantom_attribute(db, crate_id, id) => Ok(vec![]),
        GenericTypeId::Enum(id) if has_phantom_attribute(db, crate_id, id) => Ok(vec![]),
        GenericTypeId::Struct(id) => Ok(db.struct_members(id)?.values().map(|m| m.ty).collect()),
        GenericTypeId::Enum(id) => db
            .enum_variants(id)?
            .values()
            .map(|variant_id| Ok(db.variant_semantic(id, *variant_id)?.ty))
            .collect(),
        GenericTypeId::Extern(_) => Ok(vec![]),
    }
}

/// The first gap in a circuit's sorted input indices.
#[derive(Clone, Copy, Debug, PartialEq, Eq, salsa::SalsaValue)]
struct CircuitInputIndexViolation {
    expected: usize,
    actual: usize,
}

/// Finds a malformed `core::circuit::Circuit` nested in `ty`.
///
/// Sierra lays out circuit inputs in index order, so the indices reachable from the circuit's
/// outputs must be exactly `0..n`. Detecting the gap while the type still has a source location
/// lets the compiler report a diagnostic instead of failing during Sierra type specialization.
#[salsa::tracked(returns(copy))]
fn circuit_input_index_violation<'db>(
    db: &'db dyn Database,
    ty: TypeId<'db>,
) -> Option<CircuitInputIndexViolation> {
    let circuit_module = ModuleHelper::core(db).submodule("circuit");
    let circuit_extern_id = circuit_module.extern_type_id("Circuit");
    let circuit_input_extern_id = circuit_module.extern_type_id("CircuitInput");
    let mut visited = OrderedHashSet::<TypeId<'db>>::default();
    let mut stack = vec![ty];

    while let Some(ty) = stack.pop() {
        if !visited.insert(ty) {
            continue;
        }
        match ty.long(db) {
            TypeLongId::Concrete(ConcreteTypeId::Extern(extrn)) => {
                let ConcreteExternTypeLongId { extern_type_id, generic_args } = extrn.long(db);
                if *extern_type_id != circuit_extern_id {
                    stack.extend(
                        generic_args
                            .iter()
                            .filter_map(|arg| try_extract_matches!(arg, GenericArgumentId::Type)),
                    );
                } else if let [GenericArgumentId::Type(outputs)] = generic_args[..]
                    && let Some((expected, actual)) =
                        non_contiguous_circuit_input(db, outputs, circuit_input_extern_id)
                {
                    return Some(CircuitInputIndexViolation { expected, actual });
                }
            }
            TypeLongId::Concrete(ConcreteTypeId::Struct(id)) => {
                stack.extend(db.concrete_struct_members(*id).ok()?.iter().map(|(_, m)| m.ty));
            }
            TypeLongId::Concrete(ConcreteTypeId::Enum(id)) => {
                stack.extend(db.concrete_enum_variants(*id).ok()?.iter().map(|v| v.ty));
            }
            TypeLongId::Tuple(types) => stack.extend(types.iter().copied()),
            TypeLongId::Snapshot(inner) => stack.push(*inner),
            TypeLongId::FixedSizeArray { type_id, .. } => stack.push(*type_id),
            TypeLongId::Closure(closure) => stack.extend(closure.captured_types.iter().copied()),
            TypeLongId::GenericParameter(_)
            | TypeLongId::Var(_)
            | TypeLongId::NumericLiteral(_)
            | TypeLongId::Coupon(_)
            | TypeLongId::ImplType(_)
            | TypeLongId::Missing(_) => {}
        }
    }
    None
}

/// Returns the first missing index in the input set reachable from `outputs`.
fn non_contiguous_circuit_input<'db>(
    db: &'db dyn Database,
    outputs: TypeId<'db>,
    circuit_input_extern_id: ExternTypeId<'db>,
) -> Option<(usize, usize)> {
    let mut visited = OrderedHashSet::<TypeId<'db>>::default();
    let mut input_indices = OrderedHashSet::<usize>::default();
    let mut stack = vec![outputs];

    while let Some(ty) = stack.pop() {
        if !visited.insert(ty) {
            continue;
        }
        match ty.long(db) {
            TypeLongId::Concrete(ConcreteTypeId::Extern(extrn)) => {
                let ConcreteExternTypeLongId { extern_type_id, generic_args } = extrn.long(db);
                if *extern_type_id == circuit_input_extern_id {
                    if let [GenericArgumentId::Constant(index)] = generic_args[..]
                        && let Some(index) = index.to_int(db)
                        && let Some(index) = index.to_usize()
                    {
                        input_indices.insert(index);
                    }
                    continue;
                }
                stack.extend(
                    generic_args
                        .iter()
                        .filter_map(|arg| try_extract_matches!(arg, GenericArgumentId::Type)),
                );
            }
            TypeLongId::Tuple(types) => stack.extend(types.iter().copied()),
            TypeLongId::Missing(_) => return None,
            _ => {}
        }
    }

    input_indices
        .into_iter()
        .sorted_unstable()
        .enumerate()
        .find(|(expected, actual)| expected != actual)
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum TypeSizeInformation {
    /// The type has an infinite size - caused by a recursion in it.
    /// If the type simply holds an infinite type, it would be considered `Other`, for diagnostics
    /// reasons.
    Infinite,
    /// The type is zero size.
    ZeroSized,
    /// The typed has some none zero size.
    Other,
}

/// Implementation of [TypesSemantic::type_size_info].
fn type_size_info(db: &dyn Database, ty: TypeId<'_>) -> Maybe<TypeSizeInformation> {
    match ty.long(db) {
        TypeLongId::Concrete(concrete_type_id) => match concrete_type_id {
            ConcreteTypeId::Struct(id) => {
                if check_all_type_are_zero_sized(
                    db,
                    db.concrete_struct_members(*id)?.iter().map(|(_, member)| &member.ty),
                )? {
                    return Ok(TypeSizeInformation::ZeroSized);
                }
            }
            ConcreteTypeId::Enum(id) => {
                for variant in &db.concrete_enum_variants(*id)? {
                    // Recursive calling in order to find infinite sized types.
                    db.type_size_info(variant.ty)?;
                }
            }
            ConcreteTypeId::Extern(_) => {}
        },
        TypeLongId::Tuple(types) => {
            if check_all_type_are_zero_sized(db, types.iter())? {
                return Ok(TypeSizeInformation::ZeroSized);
            }
        }
        TypeLongId::Snapshot(ty) => {
            if db.type_size_info(*ty)? == TypeSizeInformation::ZeroSized {
                return Ok(TypeSizeInformation::ZeroSized);
            }
        }
        TypeLongId::Closure(closure_ty) => {
            if check_all_type_are_zero_sized(db, closure_ty.captured_types.iter())? {
                return Ok(TypeSizeInformation::ZeroSized);
            }
        }
        TypeLongId::Coupon(_) => return Ok(TypeSizeInformation::ZeroSized),
        TypeLongId::GenericParameter(_)
        | TypeLongId::Var(_)
        | TypeLongId::NumericLiteral(_)
        | TypeLongId::Missing(_)
        | TypeLongId::ImplType(_) => {}
        TypeLongId::FixedSizeArray { type_id, size } => {
            if matches!(size.long(db), ConstValue::Int(value,_) if value.is_zero())
                || db.type_size_info(*type_id)? == TypeSizeInformation::ZeroSized
            {
                return Ok(TypeSizeInformation::ZeroSized);
            }
        }
    }
    Ok(TypeSizeInformation::Other)
}

/// Query implementation of [TypesSemantic::type_size_info].
#[salsa::tracked(returns(clone), cycle_result=type_size_info_cycle)]
fn type_size_info_tracked<'db>(
    db: &'db dyn Database,
    ty: TypeId<'db>,
) -> Maybe<TypeSizeInformation> {
    type_size_info(db, ty)
}

/// Checks if all types in the iterator are zero sized.
fn check_all_type_are_zero_sized<'a>(
    db: &dyn Database,
    types: impl Iterator<Item = &'a TypeId<'a>>,
) -> Maybe<bool> {
    let mut zero_sized = true;
    for ty in types {
        if db.type_size_info(*ty)? != TypeSizeInformation::ZeroSized {
            zero_sized = false;
        }
    }
    Ok(zero_sized)
}

/// Cycle handling of [TypesSemantic::type_size_info].
fn type_size_info_cycle<'db>(
    _db: &'db dyn Database,
    _id: salsa::Id,
    _ty: TypeId<'db>,
) -> Maybe<TypeSizeInformation> {
    Ok(TypeSizeInformation::Infinite)
}

// TODO(spapini): type info lookup for non generic types needs to not depend on lookup_context.
// This is to ensure that sierra generator will see a consistent type info of types.
/// Implementation of [TypesSemantic::type_info].
fn type_info<'db>(
    db: &'db dyn Database,
    lookup_context: ImplLookupContextId<'db>,
    ty: TypeId<'db>,
) -> TypeInfo<'db> {
    // Dummy stable pointer for type inference variables, since inference is disabled.
    let droppable = get_impl_at_context(db, lookup_context, concrete_drop_trait(db, ty), None);
    let copyable = get_impl_at_context(db, lookup_context, concrete_copy_trait(db, ty), None);
    let destruct_impl =
        get_impl_at_context(db, lookup_context, concrete_destruct_trait(db, ty), None);
    let panic_destruct_impl =
        get_impl_at_context(db, lookup_context, concrete_panic_destruct_trait(db, ty), None);
    TypeInfo { droppable, copyable, destruct_impl, panic_destruct_impl }
}

/// Query implementation of [TypesSemantic::type_info].
#[salsa::tracked(returns(clone))]
fn type_info_tracked<'db>(
    db: &'db dyn Database,
    lookup_context: ImplLookupContextId<'db>,
    ty: TypeId<'db>,
) -> TypeInfo<'db> {
    type_info(db, lookup_context, ty)
}

/// Solves a concrete trait without any constraints.
/// Only works when the given trait is var free.
fn solve_concrete_trait_no_constraints<'db>(
    db: &'db dyn Database,
    lookup_context: ImplLookupContextId<'db>,
    id: ConcreteTraitId<'db>,
) -> Result<ImplId<'db>, InferenceError<'db>> {
    let lookup_context = lookup_context.enriched(db, id);
    match db.canonic_trait_solutions(
        CanonicalTrait { id, mappings: Default::default() },
        lookup_context,
        Default::default(),
    )? {
        SolutionSet::None => Err(InferenceError::NoImplsFound(id)),
        SolutionSet::Unique(solution) => Ok(solution.0),
        SolutionSet::Ambiguous(ambiguity) => Err(InferenceError::Ambiguity(ambiguity)),
    }
}

/// Implementation of [TypesSemantic::copyable].
fn copyable<'db>(
    db: &'db dyn Database,
    ty: TypeId<'db>,
) -> Result<ImplId<'db>, InferenceError<'db>> {
    solve_concrete_trait_no_constraints(
        db,
        ImplLookupContext::new_from_type(ty, db).intern(db),
        concrete_copy_trait(db, ty),
    )
}

/// Query implementation of [TypesSemantic::copyable].
#[salsa::tracked(returns(clone))]
fn copyable_tracked<'db>(
    db: &'db dyn Database,
    ty: TypeId<'db>,
) -> Result<ImplId<'db>, InferenceError<'db>> {
    copyable(db, ty)
}

/// Implementation of [TypesSemantic::droppable].
fn droppable<'db>(
    db: &'db dyn Database,
    ty: TypeId<'db>,
) -> Result<ImplId<'db>, InferenceError<'db>> {
    solve_concrete_trait_no_constraints(
        db,
        ImplLookupContext::new_from_type(ty, db).intern(db),
        concrete_drop_trait(db, ty),
    )
}

/// Query implementation of [TypesSemantic::droppable].
#[salsa::tracked(returns(clone))]
fn droppable_tracked<'db>(
    db: &'db dyn Database,
    ty: TypeId<'db>,
) -> Result<ImplId<'db>, InferenceError<'db>> {
    droppable(db, ty)
}

/// Implementation of [PrivTypesSemantic::priv_type_is_fully_concrete].
fn priv_type_is_fully_concrete(db: &dyn Database, ty: TypeId<'_>) -> bool {
    match ty.long(db) {
        TypeLongId::Concrete(concrete_type_id) => concrete_type_id.is_fully_concrete(db),
        TypeLongId::Tuple(types) => types.iter().all(|ty| ty.is_fully_concrete(db)),
        TypeLongId::Snapshot(ty) => ty.is_fully_concrete(db),
        TypeLongId::GenericParameter(_)
        | TypeLongId::Var(_)
        | TypeLongId::NumericLiteral(_)
        | TypeLongId::Missing(_)
        | TypeLongId::ImplType(_) => false,
        TypeLongId::Coupon(function_id) => function_id.is_fully_concrete(db),
        TypeLongId::FixedSizeArray { type_id, size } => {
            type_id.is_fully_concrete(db) && size.is_fully_concrete(db)
        }
        TypeLongId::Closure(closure) => {
            closure.parent_function.map(|id| id.is_fully_concrete(db)).unwrap_or(true)
                && closure.param_tys.iter().all(|param| param.is_fully_concrete(db))
                && closure.ret_ty.is_fully_concrete(db)
        }
    }
}

/// Query implementation of [PrivTypesSemantic::priv_type_is_fully_concrete].
#[salsa::tracked(returns(copy))]
pub fn priv_type_is_fully_concrete_tracked<'db>(db: &'db dyn Database, ty: TypeId<'db>) -> bool {
    priv_type_is_fully_concrete(db, ty)
}

pub fn priv_type_is_var_free<'db>(db: &'db dyn Database, ty: TypeId<'db>) -> bool {
    match ty.long(db) {
        TypeLongId::Concrete(concrete_type_id) => concrete_type_id.is_var_free(db),
        TypeLongId::Tuple(types) => types.iter().all(|ty| ty.is_var_free(db)),
        TypeLongId::Snapshot(ty) => ty.is_var_free(db),
        TypeLongId::Var(_) => false,
        TypeLongId::NumericLiteral(_) => false,
        TypeLongId::GenericParameter(_) | TypeLongId::Missing(_) => true,
        TypeLongId::Coupon(function_id) => function_id.is_var_free(db),
        TypeLongId::FixedSizeArray { type_id, size } => {
            type_id.is_var_free(db) && size.is_var_free(db)
        }
        // TODO(TomerStarkware): consider rename the function to `priv_type_might_need_rewrite`.
        // a var free ImplType needs to be rewritten if has impl bounds constraints.
        TypeLongId::ImplType(_) => false,
        TypeLongId::Closure(closure) => {
            chain!(&closure.captured_types, &closure.param_tys).all(|param| param.is_var_free(db))
                && closure.ret_ty.is_var_free(db)
        }
    }
}

/// Query implementation of [PrivTypesSemantic::priv_type_is_var_free].
#[salsa::tracked(returns(copy))]
pub fn priv_type_is_var_free_tracked<'db>(db: &'db dyn Database, ty: TypeId<'db>) -> bool {
    priv_type_is_var_free(db, ty)
}

pub fn priv_type_short_name(db: &dyn Database, ty: TypeId<'_>) -> String {
    match ty.long(db) {
        TypeLongId::Concrete(concrete_type_id) => {
            let mut result = concrete_type_id.generic_type(db).format(db);
            let mut generic_args = concrete_type_id.generic_args(db).into_iter().peekable();
            if generic_args.peek().is_some() {
                result.push_str("::<h0x");
                let mut hasher = Keccak256::new();
                for arg in generic_args {
                    hasher.update(arg.short_name(db).as_bytes());
                }
                for c in hasher.finalize() {
                    result.push_str(&format!("{c:x}"));
                }
                result.push('>');
            }
            result
        }
        TypeLongId::Tuple(types) => {
            let mut result = String::from("(h0x");
            let mut hasher = Keccak256::new();
            for ty in types {
                hasher.update(ty.short_name(db).as_bytes());
            }
            for c in hasher.finalize() {
                result.push_str(&format!("{c:x}"));
            }
            result.push(')');
            result
        }
        TypeLongId::Snapshot(ty) => {
            format!("@{}", ty.short_name(db))
        }
        TypeLongId::FixedSizeArray { type_id, size } => {
            format!("[{}; {:?}]", type_id.short_name(db), size.debug(db))
        }
        TypeLongId::NumericLiteral(_) => "{numeric}".to_string(),
        other => other.format(db),
    }
}

#[salsa::tracked(returns(clone))]
pub fn priv_type_short_name_tracked<'db>(db: &'db dyn Database, ty: TypeId<'db>) -> String {
    priv_type_short_name(db, ty)
}

/// Peels all wrapping Snapshot (`@`) from the type.
/// Returns the number of peeled snapshots and the inner type.
pub fn peel_snapshots<'db>(db: &'db dyn Database, ty: TypeId<'db>) -> (usize, TypeLongId<'db>) {
    peel_snapshots_ex(db, ty.long(db).clone())
}

/// Same as `peel_snapshots`, but takes a `TypeLongId` instead of a `TypeId`.
pub fn peel_snapshots_ex<'db>(
    db: &'db dyn Database,
    mut long_ty: TypeLongId<'db>,
) -> (usize, TypeLongId<'db>) {
    let mut n_snapshots = 0;
    while let TypeLongId::Snapshot(ty) = long_ty {
        long_ty = ty.long(db).clone();
        n_snapshots += 1;
    }
    (n_snapshots, long_ty)
}

/// Wraps a type with Snapshot (`@`) `n_snapshots` times.
pub fn wrap_in_snapshots<'db>(
    db: &'db dyn Database,
    mut ty: TypeId<'db>,
    n_snapshots: usize,
) -> TypeId<'db> {
    for _ in 0..n_snapshots {
        ty = TypeLongId::Snapshot(ty).intern(db);
    }
    ty
}

/// Returns `true` if coupons are enabled in the module.
pub(crate) fn are_coupons_enabled(db: &dyn Database, module_id: ModuleId<'_>) -> bool {
    let owning_crate = module_id.owning_crate(db);
    let Some(config) = db.crate_config(owning_crate) else { return false };
    config.settings.experimental_features.coupons
}

/// Returns `true` if representation pointers are enabled in the module.
pub(crate) fn are_repr_ptrs_enabled(db: &dyn Database, module_id: ModuleId<'_>) -> bool {
    let owning_crate = module_id.owning_crate(db);
    db.crate_config(owning_crate)
        .is_some_and(|config| config.settings.experimental_features.repr_ptrs)
}

/// Trait for types-related semantic queries.
pub trait TypesSemantic<'db>: Database {
    /// Returns the generic params of a generic type.
    fn generic_type_generic_params(
        &'db self,
        generic_type: GenericTypeId<'db>,
    ) -> Maybe<&'db [semantic::GenericParam<'db>]> {
        match generic_type {
            GenericTypeId::Struct(id) => self.struct_generic_params(id),
            GenericTypeId::Enum(id) => self.enum_generic_params(id),
            GenericTypeId::Extern(id) => self.extern_type_declaration_generic_params(id),
        }
    }
    /// Returns true if there is only one value for the given type and hence the values of the given
    /// type are all interchangeable.
    /// Examples include the unit type tuple of a unit type and empty structs.
    /// Always returns false for extern types.
    fn single_value_type(&'db self, ty: TypeId<'db>) -> Maybe<bool> {
        single_value_type_tracked(self.as_dyn_database(), ty)
    }
    /// Returns the type size information for the given type.
    fn type_size_info(&'db self, ty: TypeId<'db>) -> Maybe<TypeSizeInformation> {
        type_size_info_tracked(self.as_dyn_database(), ty)
    }
    /// Returns the type info for a type in a context.
    fn type_info(
        &'db self,
        lookup_context: ImplLookupContextId<'db>,
        ty: TypeId<'db>,
    ) -> TypeInfo<'db> {
        type_info_tracked(self.as_dyn_database(), lookup_context, ty)
    }
    /// Returns the `Copy` impl for a type in general context.
    fn copyable(&'db self, ty: TypeId<'db>) -> Result<ImplId<'db>, InferenceError<'db>> {
        copyable_tracked(self.as_dyn_database(), ty)
    }
    /// Returns the `Drop` impl for a type in general context.
    fn droppable(&'db self, ty: TypeId<'db>) -> Result<ImplId<'db>, InferenceError<'db>> {
        droppable_tracked(self.as_dyn_database(), ty)
    }
}
impl<'db, T: Database + ?Sized> TypesSemantic<'db> for T {}

/// Private trait for types-related semantic queries.
pub trait PrivTypesSemantic<'db>: Database {
    /// Private query to check if a type is fully concrete.
    fn priv_type_is_fully_concrete(&self, ty: TypeId<'db>) -> bool {
        priv_type_is_fully_concrete_tracked(self.as_dyn_database(), ty)
    }
    /// Private query to check if a type contains no variables.
    fn priv_type_is_var_free(&self, ty: TypeId<'db>) -> bool {
        priv_type_is_var_free_tracked(self.as_dyn_database(), ty)
    }
    /// Private query for a shorter unique name for types.
    fn priv_type_short_name(&self, ty: TypeId<'db>) -> String {
        priv_type_short_name_tracked(self.as_dyn_database(), ty)
    }
}
impl<'db, T: Database + ?Sized> PrivTypesSemantic<'db> for T {}
