use cairo_lang_defs as defs;
use cairo_lang_diagnostics::Maybe;
use cairo_lang_semantic::corelib::CorelibSemantic;
use cairo_lang_semantic::items::functions::{GenericFunctionId, ImplGenericFunctionId};
use cairo_lang_semantic::items::imp::ImplLongId;
use cairo_lang_semantic::{GenericArgumentId, TypeLongId};
use cairo_lang_syntax::node::{TypedStablePtr, ast};
use cairo_lang_utils::Intern;
use cairo_lang_utils::ordered_hash_set::OrderedHashSet;
use salsa::Database;

use crate::db::{LoweringGroup, get_direct_callees};
use crate::ids::{
    ConcreteFunctionWithBodyId, FunctionId, FunctionLongId, FunctionWithBodyId,
    FunctionWithBodyLongId, GeneratedFunctionKey,
};
use crate::{DependencyType, LoweringStage};

/// Query implementation of
/// [crate::db::LoweringGroup::function_with_body_direct_callees].
#[salsa::tracked(returns(ref))]
pub fn function_with_body_direct_callees<'db>(
    db: &'db dyn Database,
    function_id: FunctionWithBodyId<'db>,
    dependency_type: DependencyType,
) -> Maybe<OrderedHashSet<FunctionId<'db>>> {
    let lowered = db.function_with_body_lowering(function_id)?;
    let bc = db.borrow_check(function_id)?;
    Ok(get_direct_callees(db, lowered, dependency_type, &bc.block_extra_calls)
        .into_iter()
        .collect())
}

/// Query implementation of
/// [crate::db::LoweringGroup::function_with_body_direct_function_with_body_callees].
#[salsa::tracked(returns(ref))]
pub fn function_with_body_direct_function_with_body_callees<'db>(
    db: &'db dyn Database,
    function_id: FunctionWithBodyId<'db>,
    dependency_type: DependencyType,
) -> Maybe<OrderedHashSet<FunctionWithBodyId<'db>>> {
    db.function_with_body_direct_callees(function_id, dependency_type)?
        .iter()
        .filter_map(|function_id| generic_function_with_body_callee(db, *function_id).transpose())
        .collect()
}

/// Resolves a direct callee to its generic [`FunctionWithBodyId`], including default trait methods
/// called via `Self` and generated closure functions whose parent is a default trait method.
fn generic_function_with_body_callee<'db>(
    db: &'db dyn Database,
    function_id: FunctionId<'db>,
) -> Maybe<Option<FunctionWithBodyId<'db>>> {
    match function_id.long(db) {
        FunctionLongId::Semantic(id) => {
            let generic_function = id.long(db).function.generic_function;
            if let GenericFunctionId::Impl(ImplGenericFunctionId { impl_id, function }) =
                generic_function
                && let ImplLongId::GeneratedImpl(imp) = impl_id.long(db)
            {
                let info = db.core_info();
                assert!(
                    [info.destruct_fn, info.panic_destruct_fn, info.call_fn, info.call_once_fn]
                        .contains(&function)
                );
                let generic_args = imp.concrete_trait(db).generic_args(db);
                let Some(GenericArgumentId::Type(ty)) = generic_args.first() else {
                    unreachable!("Expected Generated Impl to have a type argument");
                };
                let TypeLongId::Closure(ty) = ty.long(db) else {
                    unreachable!("Expected Generated Impl to have a closure type argument");
                };
                let Some(parent) = generic_semantic_function_with_body(
                    db,
                    ty.parent_function?.long(db).function.generic_function,
                )?
                else {
                    return Ok(None);
                };
                let key = GeneratedFunctionKey::TraitFunc(function, ty.params_location);
                return Ok(Some(FunctionWithBodyLongId::Generated { parent, key }.intern(db)));
            }
            Ok(generic_semantic_function_with_body(db, generic_function)?
                .map(|id| FunctionWithBodyLongId::Semantic(id).intern(db)))
        }
        FunctionLongId::Generated(generated) => Ok(Some(
            FunctionWithBodyLongId::Generated {
                parent: generated.parent.function_with_body_id(db),
                key: generated.key,
            }
            .intern(db),
        )),
        FunctionLongId::Specialized(_) => {
            unreachable!("Specialization of functions only occurs post concretization.")
        }
    }
}

/// Resolves a [`GenericFunctionId`] to its generic semantic [`defs::ids::FunctionWithBodyId`],
/// including default trait methods called via `Self`.
fn generic_semantic_function_with_body<'db>(
    db: &'db dyn Database,
    generic_function: GenericFunctionId<'db>,
) -> Maybe<Option<defs::ids::FunctionWithBodyId<'db>>> {
    Ok(match generic_function {
        GenericFunctionId::Free(id) => Some(defs::ids::FunctionWithBodyId::Free(id)),
        GenericFunctionId::Extern(_) => None,
        GenericFunctionId::Impl(ImplGenericFunctionId { impl_id, function }) => {
            match impl_id.long(db) {
                ImplLongId::Concrete(concrete_impl_id) => Some(
                    if let Some(impl_function) = concrete_impl_id.get_impl_function(db, function)? {
                        defs::ids::FunctionWithBodyId::Impl(impl_function)
                    } else {
                        defs::ids::FunctionWithBodyId::Trait(function)
                    },
                ),
                ImplLongId::SelfImpl(_) => matches!(
                    function.stable_ptr(db).lookup(db).body(db),
                    ast::MaybeTraitFunctionBody::Some(_)
                )
                .then_some(defs::ids::FunctionWithBodyId::Trait(function)),
                _ => None,
            }
        }
    })
}

/// Query implementation of [LoweringGroup::final_contains_call_cycle].
#[salsa::tracked(returns(copy), cycle_result=final_contains_call_cycle_handle_cycle)]
pub fn final_contains_call_cycle<'db>(
    db: &'db dyn Database,
    function_id: ConcreteFunctionWithBodyId<'db>,
) -> Maybe<bool> {
    let direct_callees = db.lowered_direct_callees_with_body(
        function_id,
        DependencyType::Call,
        LoweringStage::Final,
    )?;
    for callee in direct_callees {
        if db.final_contains_call_cycle(*callee)? {
            return Ok(true);
        }
    }

    Ok(false)
}

/// Cycle handling for [LoweringGroup::final_contains_call_cycle].
pub fn final_contains_call_cycle_handle_cycle<'db>(
    _db: &'db dyn Database,
    _id: salsa::Id,
    _function_id: ConcreteFunctionWithBodyId<'db>,
) -> Maybe<bool> {
    Ok(true)
}

/// Query implementation of [LoweringGroup::in_cycle].
#[salsa::tracked(returns(copy))]
pub fn in_cycle<'db>(
    db: &'db dyn Database,
    function_id: FunctionWithBodyId<'db>,
    dependency_type: DependencyType,
) -> Maybe<bool> {
    if db
        .function_with_body_direct_function_with_body_callees(function_id, dependency_type)?
        .contains(&function_id)
    {
        return Ok(true);
    }
    Ok(db.function_with_body_scc(function_id, dependency_type).len() > 1)
}

/// Query implementation of [LoweringGroup::concrete_in_cycle].
#[salsa::tracked(returns(copy))]
pub fn concrete_in_cycle<'db>(
    db: &'db dyn Database,
    function_id: ConcreteFunctionWithBodyId<'db>,
    dependency_type: DependencyType,
    stage: LoweringStage,
) -> Maybe<bool> {
    if db
        .lowered_direct_callees_with_body(function_id, dependency_type, stage)?
        .contains(&function_id)
    {
        return Ok(true);
    }
    Ok(db.lowered_scc(function_id, dependency_type, stage).len() > 1)
}
