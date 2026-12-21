use cairo_lang_defs::ids::{EnumId, LanguageElementId, ModuleId, NamedLanguageElementId, StructId};
use cairo_lang_defs::plugin::PluginDiagnostic;
use cairo_lang_filesystem::ids::{DbJoin, SmolStrId};
use cairo_lang_semantic::corelib::{CorelibSemantic, core_bool_ty};
use cairo_lang_semantic::helper::ModuleHelper;
use cairo_lang_semantic::items::attribute::SemanticQueryAttrs;
use cairo_lang_semantic::items::enm::EnumSemantic;
use cairo_lang_semantic::items::imp::{ImplLookupContext, ImplSemantic};
use cairo_lang_semantic::items::module::ModuleSemantic;
use cairo_lang_semantic::items::structure::{Member, StructSemantic};
use cairo_lang_semantic::plugin::AnalyzerPlugin;
use cairo_lang_semantic::resolve::ResolvedGenericItem;
use cairo_lang_semantic::types::get_impl_at_context;
use cairo_lang_semantic::{
    ConcreteStructId, ConcreteTraitId, ConcreteTraitLongId, ConcreteTypeId, GenericArgumentId,
    TypeId, TypeLongId,
};
use cairo_lang_syntax::attribute::consts::{ALLOW_ATTR, PHANTOM_ATTR};
use cairo_lang_syntax::node::helpers::QueryAttrs;
use cairo_lang_syntax::node::ids::SyntaxStablePtrId;
use cairo_lang_syntax::node::{TypedStablePtr, TypedSyntaxNode};
use cairo_lang_utils::Intern;
use salsa::Database;

use crate::abi::{ABIError, AbiBuilder, BuilderConfig};
use crate::contract::module_contract;
use crate::plugin::consts::{
    COMPONENT_ATTR, CONTRACT_ATTR, EMBEDDABLE_ATTR, INTERFACE_ATTR, STORAGE_ATTR,
    STORAGE_NODE_ATTR, STORAGE_STRUCT_NAME, STORE_TRAIT,
};
use crate::plugin::storage_interfaces::{StorageMemberKind, get_member_storage_config};
use crate::plugin::utils::has_derive;

const ALLOW_NO_DEFAULT_VARIANT_ATTR: &str = "starknet::store_no_default_variant";
const ALLOW_COLLIDING_PATHS_ATTR: &str = "starknet::colliding_storage_paths";
const ALLOW_INVALID_STORAGE_MEMBERS_ATTR: &str = "starknet::invalid_storage_member_types";

/// Plugin to add diagnostics for contracts for bad ABI generation.
#[derive(Default, Debug)]
pub struct ABIAnalyzer;

impl AnalyzerPlugin for ABIAnalyzer {
    fn diagnostics<'db>(
        &self,
        db: &'db dyn Database,
        module_id: ModuleId<'db>,
    ) -> Vec<PluginDiagnostic<'db>> {
        let mut diagnostics = vec![];
        add_non_starknet_interface_embeddable_diagnostics(db, module_id, &mut diagnostics);
        add_abi_diagnostics(db, module_id, &mut diagnostics);
        diagnostics
    }
}

/// Adds diagnostics for embeddable impls that do not implement a Starknet interface.
fn add_non_starknet_interface_embeddable_diagnostics<'db>(
    db: &'db dyn Database,
    module_id: ModuleId<'db>,
    diagnostics: &mut Vec<PluginDiagnostic<'db>>,
) {
    let Ok(module_data) = module_id.module_data(db) else {
        return;
    };
    for (id, item) in module_data.impls(db).iter() {
        if !item.has_attr(db, EMBEDDABLE_ATTR) {
            continue;
        }
        let Ok(impl_trait) = db.impl_def_trait(*id) else { continue };
        if !impl_trait.has_attr(db, INTERFACE_ATTR).unwrap_or(true) {
            diagnostics.push(PluginDiagnostic::warning(
                item.stable_ptr(db).untyped(),
                "Impls with the embeddable attribute must implement a starknet interface trait."
                    .to_string(),
            ));
        }
    }
}

/// Adds diagnostics for ABI generation.
fn add_abi_diagnostics<'db>(
    db: &'db dyn Database,
    module_id: ModuleId<'db>,
    diagnostics: &mut Vec<PluginDiagnostic<'db>>,
) {
    let Some(contract) = module_contract(db, module_id) else {
        return;
    };
    let Ok(abi_builder) = AbiBuilder::from_submodule(
        db,
        contract.submodule_id,
        BuilderConfig { account_contract_validations: true },
    ) else {
        return;
    };
    for err in abi_builder.errors() {
        if !matches!(err, ABIError::SemanticError) {
            let location = err.location(db).unwrap_or_else(|| {
                if let Ok(Some(attr)) = contract.module_id().find_attr(db, CONTRACT_ATTR) {
                    attr.stable_ptr.untyped()
                } else {
                    contract.submodule_id.stable_ptr(db).untyped()
                }
            });

            diagnostics.push(PluginDiagnostic::warning(
                location,
                format!("Failed to generate ABI: {err}"),
            ));
        }
    }
}

/// Plugin to add diagnostics for contracts with multiple paths to the same location in storage.
#[derive(Default, Debug)]
pub struct StorageAnalyzer;

impl AnalyzerPlugin for StorageAnalyzer {
    fn diagnostics<'db>(
        &self,
        db: &'db dyn Database,
        module_id: ModuleId<'db>,
    ) -> Vec<PluginDiagnostic<'db>> {
        let mut diagnostics = vec![];
        if let Ok(module_data) = module_id.module_data(db) {
            // Analyze all the structs in the module.
            for id in module_data.structs(db).keys() {
                // Only run the analysis on storage structs or structs with the storage attribute.
                if is_storage_struct(db, *id) {
                    analyze_storage_struct(db, *id, &mut diagnostics);
                }
            }
            // Analyze all the enums in the module.
            for (id, item) in module_data.enums(db).iter() {
                if has_derive(item, db, STORE_TRAIT).is_some()
                    && !item.has_attr_with_arg(db, ALLOW_ATTR, ALLOW_NO_DEFAULT_VARIANT_ATTR)
                {
                    add_derive_store_enum_diags(db, *id, &mut diagnostics);
                }
            }
        }
        diagnostics
    }

    fn declared_allows(&self) -> Vec<String> {
        vec![
            ALLOW_NO_DEFAULT_VARIANT_ATTR.to_string(),
            ALLOW_COLLIDING_PATHS_ATTR.to_string(),
            ALLOW_INVALID_STORAGE_MEMBERS_ATTR.to_string(),
        ]
    }
}

/// Returns whether the struct is a storage node, or the storage struct of a contract or a
/// component.
fn is_storage_struct<'db>(db: &'db dyn Database, struct_id: StructId<'db>) -> bool {
    let module_id = struct_id.parent_module(db);
    struct_id.has_attr(db, STORAGE_NODE_ATTR) == Ok(true)
        || struct_id.has_attr(db, STORAGE_ATTR) == Ok(true)
        || (struct_id.name(db).long(db) == STORAGE_STRUCT_NAME
            && (module_id.has_attr(db, CONTRACT_ATTR) == Ok(true)
                || module_id.has_attr(db, COMPONENT_ATTR) == Ok(true)))
}

/// Analyzes a storage struct:
/// - Ensures all members implement `ValidStorageTypeTrait`.
/// - Checks for multiple paths to the same location in storage.
fn analyze_storage_struct<'db>(
    db: &'db dyn Database,
    struct_id: StructId<'db>,
    diagnostics: &mut Vec<PluginDiagnostic<'db>>,
) {
    let Ok(members) = db.struct_members(struct_id) else {
        return;
    };
    let allow_invalid_members =
        struct_id.has_attr_with_arg(db, ALLOW_ATTR, ALLOW_INVALID_STORAGE_MEMBERS_ATTR) == Ok(true);
    let allow_collisions =
        struct_id.has_attr_with_arg(db, ALLOW_ATTR, ALLOW_COLLIDING_PATHS_ATTR) == Ok(true);

    let lookup_context = ImplLookupContext::new(
        struct_id.parent_module(db),
        match db.struct_generic_params(struct_id) {
            Ok(params) => params.iter().map(|p| p.id()).collect(),
            Err(_) => return,
        },
        db,
    )
    .intern(db);
    let paths_data = &mut StorageStructMembers::new(db);

    for (member_name, member) in members.iter() {
        let member_ast = member.id.stable_ptr(db).lookup(db);
        let member_allows_invalid =
            member_ast.has_attr_with_arg(db, ALLOW_ATTR, ALLOW_INVALID_STORAGE_MEMBERS_ATTR);

        if !(allow_invalid_members || member_allows_invalid) {
            let concrete_trait_id = concrete_valid_storage_trait(db, member.ty);
            let inference_result = get_impl_at_context(db, lookup_context, concrete_trait_id, None);

            if let Err(inference_error) = inference_result {
                let type_pointer = member_ast.type_clause(db).ty(db);
                diagnostics.push(PluginDiagnostic::warning(
                    type_pointer.stable_ptr(db),
                    format!(
                        "Missing `ValidStorageTypeTrait` for member type. Inference failed with: \
                         `{}`. Possible solutions: implement `Store`, mark type with \
                         `#[storage_node]`, or use valid args for `Vec` or `Map` library types. \
                         To suppress this warning, use \
                         `#[allow(starknet::invalid_storage_member_types)]`.",
                        inference_error.format(db, struct_id.parent_module(db))
                    ),
                ));
            }
        }

        // Check for storage path collisions.
        if allow_collisions
            || member_ast.has_attr_with_arg(db, ALLOW_ATTR, ALLOW_COLLIDING_PATHS_ATTR)
        {
            continue;
        }

        member_analyze(
            db,
            member,
            *member_name,
            paths_data,
            None,
            member_ast.name(db).stable_ptr(db).untyped(),
            diagnostics,
        );
    }
}

/// A location in the address space of an analyzed storage struct.
#[derive(Clone, Copy, PartialEq, Eq)]
enum StorageSlot<'db> {
    /// The address of the struct itself, used by flat values.
    Base,
    /// The address derived from a member name.
    Named(SmolStrId<'db>),
    /// The entries of a flat collection, derived directly from its keys.
    Entries {
        /// Whether a key may be the hash of a member name.
        may_hit_names: bool,
        /// Whether the collection also uses the address of the struct itself, as the length of a
        /// `Vec` does.
        uses_base: bool,
    },
}

impl StorageSlot<'_> {
    /// Returns whether the two slots may share an address.
    fn collides_with(&self, other: &Self) -> bool {
        match (self, other) {
            // Conservative, as entries of collections with different key types may be disjoint.
            (Self::Entries { .. }, Self::Entries { .. }) => true,
            (Self::Base, Self::Entries { uses_base, .. })
            | (Self::Entries { uses_base, .. }, Self::Base) => *uses_base,
            (Self::Named(_), Self::Entries { may_hit_names, .. })
            | (Self::Entries { may_hit_names, .. }, Self::Named(_)) => *may_hit_names,
            _ => self == other,
        }
    }
}

/// The maximal number of nested flattened structs followed by the storage analyzer.
const MAX_FLATTENING_DEPTH: usize = 16;

/// The maximal number of flattened structs followed by the storage analyzer for a single struct.
const MAX_FLATTENED_STRUCTS: usize = 256;

/// A slot used by a member of an analyzed storage struct.
struct UsedSlot<'db> {
    slot: StorageSlot<'db>,
    /// The path to the member in actual user code.
    path: Vec<SmolStrId<'db>>,
    /// The index of the first slot of the flattened struct allowing the collisions of this slot.
    /// Set when the slot is added, and cleared by `member_analyze` once it is done flattening
    /// that struct, so the slot is ignored only by the members of that struct.
    allow_scope: Option<usize>,
}

/// Helper for the storage analyzer.
struct StorageStructMembers<'db> {
    /// The `Vec` storage collection.
    vec_id: StructId<'db>,
    /// The `Map` storage collection.
    map_id: StructId<'db>,
    /// The slots in actual storage.
    slots: Vec<UsedSlot<'db>>,
    /// The structs being flattened on the path to the current member.
    flattened: Vec<ConcreteStructId<'db>>,
    /// The path in actual user code to the current member.
    path: Vec<SmolStrId<'db>>,
    /// The number of structs flattened so far.
    flattened_count: usize,
    /// Whether some flattened struct was not followed, as a limit was reached.
    truncated: bool,
}

impl<'db> StorageStructMembers<'db> {
    fn new(db: &'db dyn Database) -> Self {
        let storage = ModuleHelper::core(db).submodule("starknet").submodule("storage");
        Self {
            vec_id: storage.submodule("vec").struct_id("Vec"),
            map_id: storage.submodule("map").struct_id("Map"),
            slots: vec![],
            flattened: vec![],
            path: vec![],
            flattened_count: 0,
            truncated: false,
        }
    }

    /// Adds the slot of the current member, reporting a collision with a previous slot.
    fn handle(
        &mut self,
        db: &'db dyn Database,
        slot: StorageSlot<'db>,
        allow_scope: Option<usize>,
        pointer_to_code: SyntaxStablePtrId<'db>,
        diagnostics: &mut Vec<PluginDiagnostic<'db>>,
    ) {
        // An allow covers only the collisions within the flattened struct declaring it.
        let checked = &self.slots[..allow_scope.unwrap_or(self.slots.len())];
        let mut candidates = checked.iter().filter(|other| other.allow_scope.is_none());
        // Equal entries may still have different keys, so only other slots have exact matches.
        let exact = if matches!(slot, StorageSlot::Entries { .. }) {
            None
        } else {
            candidates.clone().find(|other| other.slot == slot)
        };
        if let Some(existing) =
            exact.or_else(|| candidates.find(|other| slot.collides_with(&other.slot)))
        {
            diagnostics.push(PluginDiagnostic::warning(
                pointer_to_code,
                format!(
                    "The path `{}` collides with existing path `{}`. Fix or add \
                     `#[allow({ALLOW_COLLIDING_PATHS_ATTR})]` if intentional.",
                    self.path.join(db, "."),
                    existing.path.join(db, ".")
                ),
            ));
        }
        self.slots.push(UsedSlot { slot, path: self.path.clone(), allow_scope });
    }

    /// Returns the slot of a flat member of a collection type, such as `Map` or `Vec`.
    fn flat_collection_slot(
        &self,
        db: &'db dyn Database,
        collection: ConcreteStructId<'db>,
    ) -> StorageSlot<'db> {
        let struct_id = collection.struct_id(db);
        if struct_id == self.vec_id {
            // A `u64` index is never the hash of a member name.
            return StorageSlot::Entries { may_hit_names: false, uses_base: true };
        }
        if struct_id != self.map_id {
            return StorageSlot::Entries { may_hit_names: true, uses_base: true };
        }
        let info = db.core_info();
        // Keys hashed as small felts are never the hash of a member name.
        let may_hit_names = !matches!(
            collection.long(db).generic_args.first(),
            Some(GenericArgumentId::Type(key)) if [
                info.u8, info.u16, info.u32, info.u64, info.u128, info.u256, core_bool_ty(db),
            ]
            .contains(key)
        );
        StorageSlot::Entries { may_hit_names, uses_base: false }
    }
}

/// This function is called recursively to analyze all the members of a struct.
/// A member with no storage attribute is added to the `StorageStructMembers` struct by its name.
/// A `flat` or `substorage` member of a storage struct type is recursively analyzed, with all the
/// members of the struct that the member points to. Collisions allowed by that struct or by its
/// members are ignored only among its own members, as given by `allow_scope`.
/// Any other `flat` member is added as the slot it occupies in the analyzed struct itself.
/// For example, if the path is:
/// member1.member2.member3
/// where member1 is flat with a member member2 which is flat and a member member3 which is not
/// flat, The function will iterate until it reaches member3 and add the path
/// member1.member2.member3 to the `StorageStructMembers` struct.
fn member_analyze<'db>(
    db: &'db dyn Database,
    member: &Member<'db>,
    member_name: SmolStrId<'db>,
    paths_data: &mut StorageStructMembers<'db>,
    allow_scope: Option<usize>,
    pointer_to_code: SyntaxStablePtrId<'db>,
    diagnostics: &mut Vec<PluginDiagnostic<'db>>,
) {
    paths_data.path.push(member_name);
    member_analyze_at_path(
        db,
        member,
        member_name,
        paths_data,
        allow_scope,
        pointer_to_code,
        diagnostics,
    );
    paths_data.path.pop();
}

/// Analyzes a member, as `member_analyze`, when it is already the last element of the current path.
fn member_analyze_at_path<'db>(
    db: &'db dyn Database,
    member: &Member<'db>,
    member_name: SmolStrId<'db>,
    paths_data: &mut StorageStructMembers<'db>,
    allow_scope: Option<usize>,
    pointer_to_code: SyntaxStablePtrId<'db>,
    diagnostics: &mut Vec<PluginDiagnostic<'db>>,
) {
    let member_ast = member.id.stable_ptr(db).lookup(db);
    // Ignoring diagnostics as these would have been reported previously.
    let config = get_member_storage_config(db, &member_ast, &mut vec![]);
    if config.kind == StorageMemberKind::Basic {
        let name = config.rename.map(|rename| SmolStrId::from(db, rename)).unwrap_or(member_name);
        paths_data.handle(db, StorageSlot::Named(name), allow_scope, pointer_to_code, diagnostics);
        return;
    }
    // Skipping members with unresolved types, as these would have been reported previously.
    if member.ty.is_missing(db) {
        return;
    }
    let member_struct = match member.ty.long(db) {
        TypeLongId::Concrete(ConcreteTypeId::Struct(member_struct)) => Some(*member_struct),
        _ => None,
    };
    let Some(member_struct) = member_struct.filter(|id| {
        config.kind == StorageMemberKind::SubStorage || is_storage_struct(db, id.struct_id(db))
    }) else {
        let slot = if config.kind != StorageMemberKind::Flat {
            StorageSlot::Named(member_name)
        } else if let Some(member_struct) = member_struct
            && member_struct.struct_id(db).has_attr(db, PHANTOM_ATTR) == Ok(true)
        {
            paths_data.flat_collection_slot(db, member_struct)
        } else {
            StorageSlot::Base
        };
        paths_data.handle(db, slot, allow_scope, pointer_to_code, diagnostics);
        return;
    };
    // Stopping on a struct flattened into itself.
    if paths_data.flattened.contains(&member_struct) {
        return;
    }
    // Bounding the work on nested generic structs.
    if paths_data.flattened.len() >= MAX_FLATTENING_DEPTH
        || paths_data.flattened_count >= MAX_FLATTENED_STRUCTS
    {
        if !paths_data.truncated {
            paths_data.truncated = true;
            diagnostics.push(PluginDiagnostic::warning(
                pointer_to_code,
                format!(
                    "The storage layout is too large to be fully checked for colliding paths, \
                     stopped at `{}`. Fix or add `#[allow({ALLOW_COLLIDING_PATHS_ATTR})]` to skip \
                     the check.",
                    paths_data.path.join(db, ".")
                ),
            ));
        }
        return;
    }
    // An error here would have been reported previously.
    let Ok(inner_members) = db.concrete_struct_members(member_struct) else {
        return;
    };
    paths_data.flattened_count += 1;
    let scope_start = paths_data.slots.len();
    let struct_allow_scope = allow_scope.or_else(|| {
        (member_struct.struct_id(db).has_attr_with_arg(db, ALLOW_ATTR, ALLOW_COLLIDING_PATHS_ATTR)
            == Ok(true))
        .then_some(scope_start)
    });
    paths_data.flattened.push(member_struct);
    for (inner_member_name, inner_member) in inner_members.iter() {
        let inner_allow_scope = struct_allow_scope.or_else(|| {
            inner_member
                .id
                .stable_ptr(db)
                .lookup(db)
                .has_attr_with_arg(db, ALLOW_ATTR, ALLOW_COLLIDING_PATHS_ATTR)
                .then_some(scope_start)
        });
        member_analyze(
            db,
            inner_member,
            *inner_member_name,
            paths_data,
            inner_allow_scope,
            pointer_to_code,
            diagnostics,
        );
    }
    paths_data.flattened.pop();
    // An inherited scope is still in effect for the rest of the struct declaring it.
    if allow_scope.is_none() {
        for used in &mut paths_data.slots[scope_start..] {
            used.allow_scope = None;
        }
    }
}

/// Adds diagnostics for an enum deriving `starknet::Store`.
///
/// Specifically finds cases missing a `#[default]` variant.
fn add_derive_store_enum_diags<'db>(
    db: &'db dyn Database,
    id: EnumId<'db>,
    diagnostics: &mut Vec<PluginDiagnostic<'db>>,
) {
    let Ok(variants) = db.enum_variants(id) else { return };
    if !variants
        .iter()
        .any(|(_, variant_id)| variant_id.stable_ptr(db).lookup(db).has_attr(db, "default"))
    {
        diagnostics.push(PluginDiagnostic::warning(
            id.stable_ptr(db).untyped(),
            format!(
                "Enum with `#[derive({STORE_TRAIT})] has no default variant. Either add one, or \
                 add `#[allow({ALLOW_NO_DEFAULT_VARIANT_ATTR})]`"
            ),
        ));
    }
}

/// Resolves the concrete `ValidStorageTypeTrait` for a given type.
fn concrete_valid_storage_trait<'db>(
    db: &'db dyn Database,
    ty: TypeId<'db>,
) -> ConcreteTraitId<'db> {
    let module_id = ModuleHelper::core(db).submodule("starknet").submodule("storage").id;
    let name = "ValidStorageTypeTrait";
    let Some(ResolvedGenericItem::Trait(trait_id)) = db
        .module_item_by_name(module_id, SmolStrId::from(db, name))
        .ok()
        .flatten()
        .and_then(|item| ResolvedGenericItem::from_module_item(db, item).ok())
    else {
        panic!("`{name}` not found in `{}`.", module_id.full_path(db));
    };
    ConcreteTraitLongId { trait_id, generic_args: vec![GenericArgumentId::Type(ty)] }.intern(db)
}
