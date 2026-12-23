use std::collections::VecDeque;

use cairo_lang_debug::DebugWithDb;
use cairo_lang_defs as defs;
use cairo_lang_defs::db::DefsGroup;
use cairo_lang_defs::ids::{
    ExternFunctionId, LanguageElementId, ModuleId, ModuleItemId, NamedLanguageElementLongId,
};
use cairo_lang_diagnostics::{Diagnostics, DiagnosticsBuilder, Maybe, MaybeAsRef};
use cairo_lang_filesystem::flag::FlagsGroup;
use cairo_lang_filesystem::ids::{CrateId, FileId, Tracked};
use cairo_lang_semantic::items::enm::SemanticEnumEx;
use cairo_lang_semantic::items::imp::ImplSemantic;
use cairo_lang_semantic::items::macro_call::MacroCallSemantic;
use cairo_lang_semantic::items::structure::StructSemantic;
use cairo_lang_semantic::items::trt::TraitSemantic;
use cairo_lang_semantic::{self as semantic, ConcreteTypeId, TypeId, TypeLongId, corelib};
use cairo_lang_utils::Intern;
use cairo_lang_utils::ordered_hash_map::OrderedHashMap;
use cairo_lang_utils::ordered_hash_set::OrderedHashSet;
use cairo_lang_utils::unordered_hash_map::UnorderedHashMap;
use cairo_lang_utils::unordered_hash_set::UnorderedHashSet;
use defs::ids::NamedLanguageElementId;
use itertools::Itertools;
use num_traits::ToPrimitive;
use salsa::{Database, Setter};

use crate::add_withdraw_gas::add_withdraw_gas;
use crate::borrow_check::{
    BorrowCheckResult, borrow_check, borrow_check_concrete_possible_withdraw_gas,
    borrow_check_possible_withdraw_gas, collect_parameter_destruct_callees,
};
use crate::cache::load_cached_crate_functions;
use crate::concretize::{concretize_function, concretize_lowered};
use crate::destructs::add_destructs;
use crate::diagnostic::{LoweringDiagnostic, LoweringDiagnosticKind};
use crate::ids::{
    ConcreteFunctionWithBodyId, ConcreteFunctionWithBodyLongId, FunctionId, FunctionLongId,
    GenericOrSpecialized,
};
use crate::inline::statements_weights::{ApproxCasmInlineWeight, InlineWeight};
use crate::inline::{
    function_inline_config, get_concrete_inline_diagnostics, get_inline_diagnostics,
};
use crate::lower::{MultiLowering, lower_semantic_function};
use crate::optimizations::config::Optimizations;
use crate::optimizations::scrub_units::scrub_units;
use crate::optimizations::strategy::{ApplyOptimization, OptimizationStrategyId};
use crate::panic::lower_panics;
use crate::specialization::specialized_function_lowered;
use crate::{
    BlockEnd, BlockId, DependencyType, Location, Lowered, LoweringStage, MatchInfo, Statement, ids,
};

type CodeSizeEstimator = fn(&dyn Database, ConcreteFunctionWithBodyId<'_>) -> Maybe<isize>;
#[salsa::input]
pub struct LoweringGroupInput {
    #[returns(ref)]
    pub optimizations: Option<Optimizations>,
    /// A configurable function to get estimated size of the function with the given id.
    /// Must be a pure function of the db - results are memoized.
    #[returns(ref)]
    code_size_estimator: Option<CodeSizeEstimator>,
}

#[salsa::tracked(returns(ref))]
pub fn lowering_group_input(db: &dyn Database) -> LoweringGroupInput {
    LoweringGroupInput::new(db, None, None)
}

/// Trait for information over the lowering.
pub trait LoweringGroup: Database {
    /// Computes the lowered representation of a function with a body, along with all it generated
    /// functions (e.g. closures, lambdas, loops, ...).
    fn priv_function_with_body_multi_lowering<'db>(
        &'db self,
        function_id: defs::ids::FunctionWithBodyId<'db>,
    ) -> Maybe<&'db MultiLowering<'db>> {
        priv_function_with_body_multi_lowering(self.as_dyn_database(), (), function_id)
            .maybe_as_ref()
    }

    /// Returns a mapping from function ids to their multi-lowerings for the given loaded from a
    /// cache for the given crate.
    fn cached_multi_lowerings<'db>(
        &'db self,
        crate_id: cairo_lang_filesystem::ids::CrateId<'db>,
    ) -> Option<&'db OrderedHashMap<defs::ids::FunctionWithBodyId<'db>, MultiLowering<'db>>> {
        cached_multi_lowerings(self.as_dyn_database(), crate_id).as_ref()
    }

    /// Computes the lowered representation of a function with a body before borrow checking.
    fn function_with_body_lowering<'db>(
        &'db self,
        function_id: ids::FunctionWithBodyId<'db>,
    ) -> Maybe<&'db Lowered<'db>> {
        function_with_body_lowering(self.as_dyn_database(), function_id)
    }

    /// Computes the borrow check result of a function.
    fn borrow_check<'db>(
        &'db self,
        function_id: ids::FunctionWithBodyId<'db>,
    ) -> Maybe<&'db BorrowCheckResult<'db>> {
        borrow_check_tracked(self.as_dyn_database(), function_id).maybe_as_ref()
    }

    /// Computes the lowered representation of a function at the requested lowering stage.
    fn lowered_body<'db>(
        &'db self,
        function_id: ids::ConcreteFunctionWithBodyId<'db>,
        stage: LoweringStage,
    ) -> Maybe<&'db Lowered<'db>> {
        lowered_body(self.as_dyn_database(), function_id, stage).maybe_as_ref()
    }

    /// Returns the set of direct callees which are functions with body of a concrete function with
    /// a body (i.e. excluding libfunc callees), at the given stage.
    fn lowered_direct_callees<'db>(
        &'db self,
        function_id: ids::ConcreteFunctionWithBodyId<'db>,
        dependency_type: DependencyType,
        stage: LoweringStage,
    ) -> Maybe<&'db [ids::FunctionId<'db>]> {
        Ok(lowered_direct_callees(self.as_dyn_database(), function_id, dependency_type, stage)
            .maybe_as_ref()?)
    }

    /// Returns the set of direct callees which are functions with body of a concrete function with
    /// a body (i.e. excluding libfunc callees), at the given stage.
    fn lowered_direct_callees_with_body<'db>(
        &'db self,
        function_id: ids::ConcreteFunctionWithBodyId<'db>,
        dependency_type: DependencyType,
        stage: LoweringStage,
    ) -> Maybe<&'db [ids::ConcreteFunctionWithBodyId<'db>]> {
        Ok(lowered_direct_callees_with_body(
            self.as_dyn_database(),
            function_id,
            dependency_type,
            stage,
        )
        .maybe_as_ref()?)
    }

    /// Aggregates function level lowering diagnostics.
    fn function_with_body_lowering_diagnostics<'db>(
        &'db self,
        function_id: ids::FunctionWithBodyId<'db>,
    ) -> Diagnostics<'db, LoweringDiagnostic<'db>> {
        function_with_body_lowering_diagnostics(self.as_dyn_database(), function_id)
    }
    /// Computes concrete cycle lowering diagnostics for a single concrete function.
    fn concrete_function_with_body_lowering_diagnostics<'db>(
        &'db self,
        function_id: ids::ConcreteFunctionWithBodyId<'db>,
    ) -> Diagnostics<'db, LoweringDiagnostic<'db>> {
        concrete_function_with_body_lowering_diagnostics(self.as_dyn_database(), function_id)
    }
    /// Collects concrete cycle lowering diagnostics reachable from a concrete function.
    fn concrete_function_lowering_diagnostics<'db>(
        &'db self,
        function_id: ids::ConcreteFunctionWithBodyId<'db>,
    ) -> Diagnostics<'db, LoweringDiagnostic<'db>> {
        concrete_function_lowering_diagnostics(self.as_dyn_database(), function_id)
    }
    /// Collects deduplicated concrete cycle lowering diagnostics across all concrete roots in a
    /// crate.
    fn crate_concrete_lowering_diagnostics<'db>(
        &'db self,
        crate_id: CrateId<'db>,
    ) -> Diagnostics<'db, LoweringDiagnostic<'db>> {
        crate_concrete_lowering_diagnostics(self.as_dyn_database(), (), crate_id)
    }
    /// Aggregates semantic function level lowering diagnostics - along with all its generated
    /// function.
    fn semantic_function_with_body_lowering_diagnostics<'db>(
        &'db self,
        function_id: defs::ids::FunctionWithBodyId<'db>,
    ) -> Maybe<Diagnostics<'db, LoweringDiagnostic<'db>>> {
        semantic_function_with_body_lowering_diagnostics(self.as_dyn_database(), (), function_id)
    }
    /// Aggregates module level lowering diagnostics.
    fn module_lowering_diagnostics<'db>(
        &'db self,
        module_id: ModuleId<'db>,
    ) -> Maybe<Diagnostics<'db, LoweringDiagnostic<'db>>> {
        module_lowering_diagnostics(self.as_dyn_database(), (), module_id)
    }

    /// Aggregates file-level lowering diagnostics.
    fn file_lowering_diagnostics<'db>(
        &'db self,
        file_id: FileId<'db>,
    ) -> Maybe<Diagnostics<'db, LoweringDiagnostic<'db>>> {
        file_lowering_diagnostics(self.as_dyn_database(), file_id)
    }

    // ### Queries related to implicits ###

    /// Returns all the implicit parameters that the function requires (according to both its
    /// signature and the functions it calls). The items in the returned vector are unique and the
    /// order is consistent, but not necessarily related to the order of the explicit implicits in
    /// the signature of the function.
    fn function_implicits<'db>(
        &'db self,
        function: ids::FunctionId<'db>,
    ) -> Maybe<Vec<TypeId<'db>>> {
        crate::implicits::function_implicits(self.as_dyn_database(), function)
    }

    // ### Queries related to panics ###

    /// Returns whether the function may panic.
    fn function_may_panic<'db>(&'db self, function: ids::FunctionId<'db>) -> Maybe<bool> {
        crate::panic::function_may_panic(self.as_dyn_database(), function)
    }

    /// Checks if the function has a block that ends with panic.
    fn has_direct_panic<'db>(
        &'db self,
        function_id: ids::ConcreteFunctionWithBodyId<'db>,
    ) -> Maybe<bool> {
        crate::panic::has_direct_panic(self.as_dyn_database(), function_id)
    }

    // ### cycles ###

    /// Returns the set of direct callees of a function with a body.
    fn function_with_body_direct_callees<'db>(
        &'db self,
        function_id: ids::FunctionWithBodyId<'db>,
        dependency_type: DependencyType,
    ) -> Maybe<&'db OrderedHashSet<ids::FunctionId<'db>>> {
        crate::graph_algorithms::cycles::function_with_body_direct_callees(
            self.as_dyn_database(),
            function_id,
            dependency_type,
        )
        .maybe_as_ref()
    }
    /// Returns the set of direct callees which are functions with body of a function with a body
    /// (i.e. excluding libfunc callees).
    fn function_with_body_direct_function_with_body_callees<'db>(
        &'db self,
        function_id: ids::FunctionWithBodyId<'db>,
        dependency_type: DependencyType,
    ) -> Maybe<&'db OrderedHashSet<ids::FunctionWithBodyId<'db>>> {
        crate::graph_algorithms::cycles::function_with_body_direct_function_with_body_callees(
            self.as_dyn_database(),
            function_id,
            dependency_type,
        )
        .maybe_as_ref()
    }

    /// Returns `true` if the function (in its final lowering representation) calls (possibly
    /// indirectly) itself, or if it calls (possibly indirectly) such a function. For example, if f0
    /// calls f1, f1 calls f2, f2 calls f3, and f3 calls f2, then [Self::final_contains_call_cycle]
    /// will return `true` for all of these functions.
    fn final_contains_call_cycle<'db>(
        &'db self,
        function_id: ids::ConcreteFunctionWithBodyId<'db>,
    ) -> Maybe<bool> {
        crate::graph_algorithms::cycles::final_contains_call_cycle(
            self.as_dyn_database(),
            function_id,
        )
    }

    /// Returns `true` if the function calls (possibly indirectly) itself. For example, if f0 calls
    /// f1, f1 calls f2, f2 calls f3, and f3 calls f2, then [Self::in_cycle] will return
    /// `true` for f2 and f3, but false for f0 and f1.
    fn in_cycle<'db>(
        &'db self,
        function_id: ids::FunctionWithBodyId<'db>,
        dependency_type: DependencyType,
    ) -> Maybe<bool> {
        crate::graph_algorithms::cycles::in_cycle(
            self.as_dyn_database(),
            function_id,
            dependency_type,
        )
    }

    /// A concrete version of `in_cycle`.
    fn concrete_in_cycle<'db>(
        &'db self,
        function_id: ids::ConcreteFunctionWithBodyId<'db>,
        dependency_type: DependencyType,
        stage: LoweringStage,
    ) -> Maybe<bool> {
        crate::graph_algorithms::cycles::concrete_in_cycle(
            self.as_dyn_database(),
            function_id,
            dependency_type,
            stage,
        )
    }

    // ### Strongly connected components ###

    /// Returns the representative of the concrete function's strongly connected component: its
    /// first member in stable order, which is independent of interning order.
    fn lowered_scc_representative<'db>(
        &'db self,
        function: ids::ConcreteFunctionWithBodyId<'db>,
        dependency_type: DependencyType,
        stage: LoweringStage,
    ) -> ConcreteSCCRepresentative<'db> {
        crate::graph_algorithms::strongly_connected_components::lowered_scc_representative(
            self.as_dyn_database(),
            function,
            dependency_type,
            stage,
        )
    }

    /// Returns all the concrete functions in the same strongly connected component as the given
    /// concrete function.
    fn lowered_scc<'db>(
        &'db self,
        function_id: ids::ConcreteFunctionWithBodyId<'db>,
        dependency_type: DependencyType,
        stage: LoweringStage,
    ) -> Vec<ids::ConcreteFunctionWithBodyId<'db>> {
        crate::graph_algorithms::strongly_connected_components::lowered_scc(
            self.as_dyn_database(),
            function_id,
            dependency_type,
            stage,
        )
    }

    /// Returns all the functions in the same strongly connected component as the given function.
    fn function_with_body_scc<'db>(
        &'db self,
        function_id: ids::FunctionWithBodyId<'db>,
        dependency_type: DependencyType,
    ) -> &'db [ids::FunctionWithBodyId<'db>] {
        crate::scc::function_with_body_scc(self.as_dyn_database(), function_id, dependency_type)
    }

    // ### Feedback set ###

    /// Returns the feedback-vertex-set of the given concrete function. A feedback-vertex-set is the
    /// set of vertices whose removal leaves a graph without cycles.
    fn function_with_body_feedback_set<'db>(
        &'db self,
        function: ids::ConcreteFunctionWithBodyId<'db>,
        stage: LoweringStage,
    ) -> Maybe<&'db OrderedHashSet<ids::ConcreteFunctionWithBodyId<'db>>> {
        crate::graph_algorithms::feedback_set::function_with_body_feedback_set(
            self.as_dyn_database(),
            function,
            stage,
        )
        .maybe_as_ref()
    }

    /// Returns whether the given function needs an additional withdraw_gas call.
    fn needs_withdraw_gas<'db>(
        &'db self,
        function: ids::ConcreteFunctionWithBodyId<'db>,
    ) -> Maybe<bool> {
        crate::graph_algorithms::feedback_set::needs_withdraw_gas(self.as_dyn_database(), function)
    }

    /// Internal query for reorder_statements to cache the function ids that can be moved.
    fn priv_movable_function_ids<'db>(&'db self) -> &'db UnorderedHashSet<ExternFunctionId<'db>> {
        crate::optimizations::config::priv_movable_function_ids(self.as_dyn_database())
    }

    // Internal query for a heuristic to decide if a given `function_id` should be inlined.
    fn priv_should_inline<'db>(
        &'db self,
        function_id: ids::ConcreteFunctionWithBodyId<'db>,
    ) -> Maybe<bool> {
        crate::inline::priv_should_inline(self.as_dyn_database(), function_id)
    }

    // Internal query for if a function is marked as `#[inline(never)]`.
    fn priv_never_inline<'db>(
        &'db self,
        function_id: ids::ConcreteFunctionWithBodyId<'db>,
    ) -> Maybe<bool> {
        crate::inline::priv_never_inline(self.as_dyn_database(), function_id)
    }

    /// Returns whether a function should be specialized.
    fn priv_should_specialize<'db>(
        &'db self,
        function_id: ids::ConcreteFunctionWithBodyId<'db>,
    ) -> Maybe<bool> {
        crate::specialization::priv_should_specialize(self.as_dyn_database(), function_id)
    }

    /// Returns the configuration struct that controls the behavior of the optimization passes.
    fn optimizations(&self) -> &Optimizations {
        let db = self.as_dyn_database();
        lowering_group_input(db).optimizations(db).as_ref().unwrap()
    }

    /// Returns the final optimization strategy that is applied on top of
    /// inlined_function_optimization_strategy.
    fn final_optimization_strategy<'db>(&'db self) -> OptimizationStrategyId<'db> {
        crate::optimizations::strategy::final_optimization_strategy(self.as_dyn_database())
    }

    /// Returns the baseline optimization strategy.
    /// This strategy is used for inlining decision and as a starting point for the final lowering.
    fn baseline_optimization_strategy<'db>(&'db self) -> OptimizationStrategyId<'db> {
        crate::optimizations::strategy::baseline_optimization_strategy(self.as_dyn_database())
    }

    /// Returns the expected size of a type.
    fn type_size<'db>(&'db self, ty: TypeId<'db>) -> usize {
        type_size(self.as_dyn_database(), ty)
    }

    /// Returns the estimated size of the function with the given id.
    fn estimate_size<'db>(&'db self, function_id: ConcreteFunctionWithBodyId<'db>) -> Maybe<isize> {
        estimate_size(self.as_dyn_database(), function_id)
    }
}
impl<T: Database + ?Sized> LoweringGroup for T {}

pub fn init_lowering_group(
    db: &mut (dyn Database + 'static),
    optimizations: Optimizations,
    code_size_estimator: Option<CodeSizeEstimator>,
) {
    lowering_group_input(db).set_optimizations(db).to(Some(optimizations));
    lowering_group_input(db).set_code_size_estimator(db).to(code_size_estimator);
}

#[derive(Debug, Eq, PartialEq, Clone, Hash)]
pub struct GenericSCCRepresentative<'db>(pub ids::FunctionWithBodyId<'db>);

#[derive(Debug, Eq, PartialEq, Clone, Hash, salsa::SalsaValue)]
pub struct ConcreteSCCRepresentative<'db>(pub ids::ConcreteFunctionWithBodyId<'db>);

// *** Main lowering phases in order.

#[salsa::tracked(returns(ref))]
fn priv_function_with_body_multi_lowering<'db>(
    db: &'db dyn Database,
    _tracked: Tracked,
    function_id: defs::ids::FunctionWithBodyId<'db>,
) -> Maybe<MultiLowering<'db>> {
    let crate_id = function_id.parent_module(db).owning_crate(db);
    if let Some(map) = db.cached_multi_lowerings(crate_id) {
        if let Some(multi_lowering) = map.get(&function_id) {
            return Ok(multi_lowering.clone());
        } else {
            panic!("function not found in cached lowering {:?}", function_id.debug(db));
        }
    };

    lower_semantic_function(db, function_id)
}

#[salsa::tracked(returns(ref))]
fn cached_multi_lowerings<'db>(
    db: &'db dyn Database,
    crate_id: cairo_lang_filesystem::ids::CrateId<'db>,
) -> Option<OrderedHashMap<defs::ids::FunctionWithBodyId<'db>, MultiLowering<'db>>> {
    load_cached_crate_functions(db, crate_id)
}

fn function_with_body_lowering<'db>(
    db: &'db dyn Database,
    function_id: ids::FunctionWithBodyId<'db>,
) -> Maybe<&'db Lowered<'db>> {
    let semantic_function_id = function_id.base_semantic_function(db);
    let multi_lowering = db.priv_function_with_body_multi_lowering(semantic_function_id)?;
    Ok(match &function_id.long(db) {
        ids::FunctionWithBodyLongId::Semantic(_) => &multi_lowering.main_lowering,
        ids::FunctionWithBodyLongId::Generated { key, .. } => {
            &multi_lowering.generated_lowerings[key]
        }
    })
}

#[salsa::tracked(returns(ref))]
fn borrow_check_tracked<'db>(
    db: &'db dyn Database,
    function_id: ids::FunctionWithBodyId<'db>,
) -> Maybe<BorrowCheckResult<'db>> {
    let lowered = db.function_with_body_lowering(function_id)?;
    let context_module = function_id.base_semantic_function(db).parent_module(db);
    Ok(borrow_check(
        db,
        context_module,
        function_id.to_concrete(db)?.is_panic_destruct_fn(db)?,
        lowered,
    ))
}

#[salsa::tracked(returns(ref))]
fn lowered_body<'db>(
    db: &'db dyn Database,
    function: ids::ConcreteFunctionWithBodyId<'db>,
    stage: LoweringStage,
) -> Maybe<Lowered<'db>> {
    Ok(match stage {
        LoweringStage::Monomorphized => match function.generic_or_specialized(db) {
            GenericOrSpecialized::Generic(generic_function_id) => {
                db.function_with_body_lowering_diagnostics(generic_function_id)
                    .check_error_free()?;
                let mut lowered = db.function_with_body_lowering(generic_function_id)?.clone();
                concretize_lowered(db, &mut lowered, &function.substitution(db)?)?;
                lowered
            }
            GenericOrSpecialized::Specialized(specialized) => {
                specialized_function_lowered(db, specialized)?
            }
        },
        LoweringStage::PreOptimizations => {
            if !matches!(function.long(db), ConcreteFunctionWithBodyLongId::Specialized(_)) {
                db.concrete_function_with_body_lowering_diagnostics(function).check_error_free()?;
            }
            let mut lowered = db.lowered_body(function, LoweringStage::Monomorphized)?.clone();
            add_withdraw_gas(db, function, &mut lowered)?;
            lower_panics(db, function, &mut lowered)?;
            add_destructs(db, function, &mut lowered);
            scrub_units(db, &mut lowered);
            lowered
        }
        LoweringStage::PostBaseline => {
            let mut lowered = db.lowered_body(function, LoweringStage::PreOptimizations)?.clone();
            db.baseline_optimization_strategy().apply(db, function, &mut lowered)?;
            lowered
        }
        LoweringStage::Final => {
            let mut lowered = db.lowered_body(function, LoweringStage::PostBaseline)?.clone();
            db.final_optimization_strategy().apply(db, function, &mut lowered)?;
            lowered
        }
    })
}

/// Given the lowering of a function, returns the set of direct dependencies of that function,
/// according to the given [DependencyType]. See [DependencyType] for more information about
/// what is considered a dependency.
pub(crate) fn get_direct_callees<'db>(
    db: &dyn Database,
    lowered_function: &Lowered<'db>,
    dependency_type: DependencyType,
    block_extra_calls: &UnorderedHashMap<BlockId, Vec<FunctionId<'db>>>,
) -> Vec<ids::FunctionId<'db>> {
    let mut direct_callees = Vec::new();
    if lowered_function.blocks.is_empty() {
        return direct_callees;
    }
    let withdraw_gas_fns =
        corelib::core_withdraw_gas_fns(db).map(|id| FunctionLongId::Semantic(id).intern(db));
    let mut visited = vec![false; lowered_function.blocks.len()];
    let mut stack = vec![BlockId(0)];
    while let Some(block_id) = stack.pop() {
        if visited[block_id.0] {
            continue;
        }
        visited[block_id.0] = true;
        let block = &lowered_function.blocks[block_id];
        for statement in &block.statements {
            if let Statement::Call(statement_call) = statement {
                // If the dependency_type is DependencyType::Cost and this call has a coupon input,
                // then the call statement has a constant cost and therefore there
                // is no cost dependency in the called function.
                if dependency_type != DependencyType::Cost || !statement_call.with_coupon {
                    direct_callees.push(statement_call.function);
                }
            }
        }
        if let Some(extra_calls) = block_extra_calls.get(&block_id) {
            direct_callees.extend(extra_calls.iter().copied());
        }
        match &block.end {
            BlockEnd::NotSet | BlockEnd::Return(..) | BlockEnd::Panic(_) => {}
            BlockEnd::Goto(next, _) => stack.push(*next),
            BlockEnd::Match { info } => {
                let mut arms = info.arms().iter();
                if let MatchInfo::Extern(s) = info {
                    direct_callees.push(s.function);
                    if DependencyType::Cost == dependency_type
                        && withdraw_gas_fns.contains(&s.function)
                    {
                        // Not following the option when successfully fetched gas.
                        arms.next();
                    }
                }
                stack.extend(arms.map(|arm| arm.block_id));
            }
        }
    }
    direct_callees
}

/// Given a vector of FunctionIds returns the vector of FunctionWithBodyIds of the
/// [ids::ConcreteFunctionWithBodyId]s.
///
/// If `dependency_type` is `DependencyType::Cost`, returns the coupon functions when
/// `coupon_buy` and `coupon_refund` are encountered.
/// For example, for `coupon_buy::<foo::Coupon>()`, `foo` will be added to the list.
fn functions_with_body_from_function_ids<'db>(
    db: &'db dyn Database,
    function_ids: &'db [ids::FunctionId<'db>],
    dependency_type: DependencyType,
) -> Maybe<Vec<ids::ConcreteFunctionWithBodyId<'db>>> {
    Ok(function_ids
        .iter()
        .map(|concrete| {
            if dependency_type == DependencyType::Cost
                && let Some(function_with_body) = extract_coupon_function(db, *concrete)?
            {
                return Ok(Some(function_with_body));
            }
            concrete.body(db)
        })
        .collect::<Maybe<Vec<_>>>()?
        .into_iter()
        .flatten()
        .collect_vec())
}

/// Given a [ids::FunctionId] that represents `coupon_buy` or `coupon_refund`, returns the coupon's
/// function.
///
/// For example, `coupon_buy::<foo::Coupon>` will return `foo`.
fn extract_coupon_function<'db>(
    db: &'db dyn Database,
    concrete: ids::FunctionId<'db>,
) -> Maybe<Option<ids::ConcreteFunctionWithBodyId<'db>>> {
    // Check that the function is a semantic function.
    let ids::FunctionLongId::Semantic(function_id) = concrete.long(db) else {
        return Ok(None);
    };

    // Check that it's an extern function named "coupon_buy" or "coupon_refund".
    let concrete_function = function_id.get_concrete(db);
    let generic_function = concrete_function.generic_function;
    let semantic::items::functions::GenericFunctionId::Extern(extern_function_id) =
        generic_function
    else {
        return Ok(None);
    };
    let name = extern_function_id.long(db).name(db).long(db);
    if !(name == "coupon_buy" || name == "coupon_refund") {
        return Ok(None);
    }

    // Extract the coupon function from the generic argument.
    let [semantic::GenericArgumentId::Type(type_id)] = concrete_function.generic_args[..] else {
        return Ok(None);
    };
    let semantic::TypeLongId::Coupon(coupon_function) = type_id.long(db) else {
        return Ok(None);
    };

    // Convert [semantic::FunctionId] to [ids::ConcreteFunctionWithBodyId].
    let Some(coupon_function_with_body_id) = coupon_function.get_concrete(db).body(db)? else {
        return Ok(None);
    };

    Ok(Some(ids::ConcreteFunctionWithBodyId::from_semantic(db, coupon_function_with_body_id)))
}

#[salsa::tracked(returns(ref))]
fn lowered_direct_callees<'db>(
    db: &'db dyn Database,
    function_id: ids::ConcreteFunctionWithBodyId<'db>,
    dependency_type: DependencyType,
    stage: LoweringStage,
) -> Maybe<Vec<ids::FunctionId<'db>>> {
    let lowered_function = db.lowered_body(function_id, stage)?;
    Ok(get_direct_callees(db, lowered_function, dependency_type, &Default::default()))
}

#[salsa::tracked(returns(ref))]
fn lowered_direct_callees_with_body<'db>(
    db: &'db dyn Database,
    function_id: ids::ConcreteFunctionWithBodyId<'db>,
    dependency_type: DependencyType,
    stage: LoweringStage,
) -> Maybe<Vec<ids::ConcreteFunctionWithBodyId<'db>>> {
    functions_with_body_from_function_ids(
        db,
        db.lowered_direct_callees(function_id, dependency_type, stage)?,
        dependency_type,
    )
}

#[salsa::tracked(returns(clone))]
fn function_with_body_lowering_diagnostics<'db>(
    db: &'db dyn Database,
    function_id: ids::FunctionWithBodyId<'db>,
) -> Diagnostics<'db, LoweringDiagnostic<'db>> {
    let mut diagnostics = DiagnosticsBuilder::default();

    if let Ok(lowered) = db.function_with_body_lowering(function_id) {
        diagnostics.extend(lowered.diagnostics.clone());
        if let Ok(bc) = db.borrow_check(function_id) {
            diagnostics.extend(bc.diagnostics.clone());
        }
        if db.flag_add_withdraw_gas()
            && matches!(db.in_cycle(function_id, DependencyType::Cost), Ok(true))
        {
            let base_semantic_function = function_id.base_semantic_function(db);
            let location = Location::new(base_semantic_function.stable_location(db));
            if !lowered.signature.panicable {
                diagnostics.add(LoweringDiagnostic {
                    location: location.clone(),
                    kind: LoweringDiagnosticKind::NoPanicFunctionCycle,
                });
            }
            let context_module = base_semantic_function.parent_module(db);
            borrow_check_possible_withdraw_gas(
                db,
                context_module,
                location.intern(db),
                lowered,
                &mut diagnostics,
            )
        }
    }

    if let Ok(diag) = get_inline_diagnostics(db, function_id) {
        diagnostics.extend(diag);
    }

    diagnostics.build()
}

/// Maximum number of polymorphically recursive instantiations of the same generic function before
/// stopping traversal to guard against unbounded polymorphic recursion.
const MAX_POLY_RECURSION_LIMIT: usize = 64;

/// Returns whether `func` carries concrete generic arguments (either on the function itself or on
/// its enclosing impl), and can therefore participate in polymorphic recursion.
fn has_generic_args(db: &dyn Database, func: ids::ConcreteFunctionWithBodyId<'_>) -> bool {
    let base = func.base_semantic_function(db).long(db);
    if !base.generic_args.is_empty() {
        return true;
    }
    matches!(
        base.generic_function,
        semantic::items::functions::GenericFunctionWithBodyId::Impl(impl_fn)
            if !impl_fn.concrete_impl_id.long(db).generic_args.is_empty()
    )
}

/// Link in the discovery-chain parent tree used to detect polymorphic recursion across both direct
/// call DFS edges and secondary `pending_roots` edges (coupons and destructors).
struct DiscoveryNode<'db> {
    generic_id: ids::FunctionWithBodyId<'db>,
    parent: Option<usize>,
}

/// Returns whether `generic_id` already appears on the discovery chain ending at `parent`.
fn has_generic_ancestor<'db>(
    discovery_nodes: &[DiscoveryNode<'db>],
    mut parent: Option<usize>,
    generic_id: ids::FunctionWithBodyId<'db>,
) -> bool {
    while let Some(id) = parent {
        let node = &discovery_nodes[id];
        if node.generic_id == generic_id {
            return true;
        }
        parent = node.parent;
    }
    false
}

/// Returns whether discovering `func` from `parent` is within `MAX_POLY_RECURSION_LIMIT`.
fn can_discover<'db>(
    db: &'db dyn Database,
    func: ids::ConcreteFunctionWithBodyId<'db>,
    parent: Option<usize>,
    discovery_nodes: &[DiscoveryNode<'db>],
    poly_recursive_visits: &UnorderedHashMap<ids::FunctionWithBodyId<'db>, usize>,
) -> bool {
    if !has_generic_args(db, func) {
        return true;
    }
    let Some(gen_id) = func.generic(db) else {
        return true;
    };
    !has_generic_ancestor(discovery_nodes, parent, gen_id)
        || poly_recursive_visits.get(&gen_id).copied().unwrap_or(0) < MAX_POLY_RECURSION_LIMIT
}

/// Checks and records admission of `func` discovered from `parent` under
/// `MAX_POLY_RECURSION_LIMIT`.
fn admit_discovery<'db>(
    db: &'db dyn Database,
    func: ids::ConcreteFunctionWithBodyId<'db>,
    parent: Option<usize>,
    discovery_nodes: &[DiscoveryNode<'db>],
    poly_recursive_visits: &mut UnorderedHashMap<ids::FunctionWithBodyId<'db>, usize>,
) -> bool {
    if !has_generic_args(db, func) {
        return true;
    }
    let Some(gen_id) = func.generic(db) else {
        return true;
    };
    if !has_generic_ancestor(discovery_nodes, parent, gen_id) {
        return true;
    }
    let visits = poly_recursive_visits.entry(gen_id).or_default();
    if *visits >= MAX_POLY_RECURSION_LIMIT {
        return false;
    }
    *visits += 1;
    true
}

/// Runs iterative Tarjan SCC over `Monomorphized` `Cost` edges starting from `starts`, restricted
/// strictly to nodes in `allowed`, and returns every node belonging to a concrete `Cost` cycle.
fn find_bounded_cost_cycle_members<'db>(
    db: &'db dyn Database,
    starts: impl IntoIterator<Item = ids::ConcreteFunctionWithBodyId<'db>>,
    allowed: &UnorderedHashSet<ids::ConcreteFunctionWithBodyId<'db>>,
) -> Vec<ids::ConcreteFunctionWithBodyId<'db>> {
    struct Frame<'db> {
        func: ids::ConcreteFunctionWithBodyId<'db>,
        neighbors: Vec<ids::ConcreteFunctionWithBodyId<'db>>,
        next_idx: usize,
    }

    let mut next_index = 0usize;
    let mut index_map = UnorderedHashMap::<ids::ConcreteFunctionWithBodyId<'db>, usize>::default();
    let mut lowlink = UnorderedHashMap::<ids::ConcreteFunctionWithBodyId<'db>, usize>::default();
    let mut on_stack = UnorderedHashSet::<ids::ConcreteFunctionWithBodyId<'db>>::default();
    let mut tarjan_stack = Vec::new();
    let mut dfs_stack: Vec<Frame<'db>> = Vec::new();
    let mut cycle_members = Vec::new();

    let push_node = |func: ids::ConcreteFunctionWithBodyId<'db>,
                     next_index: &mut usize,
                     index_map: &mut UnorderedHashMap<_, usize>,
                     lowlink: &mut UnorderedHashMap<_, usize>,
                     on_stack: &mut UnorderedHashSet<_>,
                     tarjan_stack: &mut Vec<_>,
                     dfs_stack: &mut Vec<Frame<'db>>| {
        let idx = *next_index;
        *next_index += 1;
        index_map.insert(func, idx);
        lowlink.insert(func, idx);
        tarjan_stack.push(func);
        on_stack.insert(func);

        let neighbors = db
            .lowered_direct_callees_with_body(
                func,
                DependencyType::Cost,
                LoweringStage::Monomorphized,
            )
            .map(|callees| callees.iter().copied().filter(|w| allowed.contains(w)).collect())
            .unwrap_or_default();

        dfs_stack.push(Frame { func, neighbors, next_idx: 0 });
    };

    for start in starts {
        if !allowed.contains(&start) || index_map.contains_key(&start) {
            continue;
        }
        push_node(
            start,
            &mut next_index,
            &mut index_map,
            &mut lowlink,
            &mut on_stack,
            &mut tarjan_stack,
            &mut dfs_stack,
        );
        while let Some(frame) = dfs_stack.last_mut() {
            let v = frame.func;
            if frame.next_idx < frame.neighbors.len() {
                let w = frame.neighbors[frame.next_idx];
                frame.next_idx += 1;
                if !index_map.contains_key(&w) {
                    push_node(
                        w,
                        &mut next_index,
                        &mut index_map,
                        &mut lowlink,
                        &mut on_stack,
                        &mut tarjan_stack,
                        &mut dfs_stack,
                    );
                } else if on_stack.contains(&w) {
                    let w_idx = index_map[&w];
                    let v_low = lowlink.get_mut(&v).unwrap();
                    if w_idx < *v_low {
                        *v_low = w_idx;
                    }
                }
            } else {
                let popped = dfs_stack.pop().unwrap();
                let v_low = lowlink[&v];
                if let Some(parent) = dfs_stack.last() {
                    let parent_low = lowlink.get_mut(&parent.func).unwrap();
                    if v_low < *parent_low {
                        *parent_low = v_low;
                    }
                }
                if v_low == index_map[&v] {
                    let mut scc = Vec::new();
                    while let Some(node) = tarjan_stack.pop() {
                        on_stack.remove(&node);
                        scc.push(node);
                        if node == v {
                            break;
                        }
                    }
                    if scc.len() > 1 || popped.neighbors.contains(&v) {
                        cycle_members.extend(scc);
                    }
                }
            }
        }
    }

    cycle_members
}

/// Computes lowering diagnostics for a concrete function in a concrete call/cost cycle that was
/// missed by the generic cycle graph, plus any concrete destructor bodies needed for its
/// parameters on a `withdraw_gas` panic arm when `collect_destruct_callees` is true.
fn check_concrete_function_cycle_diagnostics<'db>(
    db: &'db dyn Database,
    function_id: ids::ConcreteFunctionWithBodyId<'db>,
    in_call_cycle: bool,
    in_cost_cycle: bool,
    collect_destruct_callees: bool,
    diagnostics: &mut DiagnosticsBuilder<'db, LoweringDiagnostic<'db>>,
) -> Vec<ids::ConcreteFunctionWithBodyId<'db>> {
    let GenericOrSpecialized::Generic(generic_function_id) = function_id.generic_or_specialized(db)
    else {
        return vec![];
    };
    let Ok(lowered) = db.lowered_body(function_id, LoweringStage::Monomorphized) else {
        return vec![];
    };

    let mut resolved_destruct_callees = vec![];
    if in_cost_cycle && db.flag_add_withdraw_gas() {
        let in_generic_cost_cycle =
            matches!(db.in_cycle(generic_function_id, DependencyType::Cost), Ok(true));
        if in_generic_cost_cycle {
            if collect_destruct_callees {
                resolved_destruct_callees = collect_parameter_destruct_callees(db, lowered);
            }
        } else if let Ok(stable_location) = function_id.stable_location(db) {
            let location = Location::new(stable_location);
            if !lowered.signature.panicable {
                diagnostics.add(LoweringDiagnostic {
                    location: location.clone(),
                    kind: LoweringDiagnosticKind::NoPanicFunctionCycle,
                });
            }
            let context_module =
                function_id.base_semantic_function(db).function_with_body_id(db).parent_module(db);
            resolved_destruct_callees = borrow_check_concrete_possible_withdraw_gas(
                db,
                context_module,
                location.intern(db),
                lowered,
                diagnostics,
            );
        }
    }

    if in_call_cycle
        && let Ok(diag) = get_concrete_inline_diagnostics(db, function_id, generic_function_id)
        && !diag.is_empty()
    {
        diagnostics.extend(diag);
    }

    resolved_destruct_callees
}

/// Computes lowering diagnostics for a single concrete function in a concrete call/cost cycle
/// missed by the generic cycle graph.
#[salsa::tracked(returns(clone))]
fn concrete_function_with_body_lowering_diagnostics<'db>(
    db: &'db dyn Database,
    function_id: ids::ConcreteFunctionWithBodyId<'db>,
) -> Diagnostics<'db, LoweringDiagnostic<'db>> {
    let mut diagnostics = DiagnosticsBuilder::default();
    let in_cost_cycle = db.flag_add_withdraw_gas()
        && matches!(
            db.concrete_in_cycle(function_id, DependencyType::Cost, LoweringStage::Monomorphized),
            Ok(true)
        );
    let in_call_cycle = matches!(
        function_inline_config(db, function_id),
        Ok(semantic::items::functions::InlineConfiguration::Always(_))
    ) && matches!(
        db.concrete_in_cycle(function_id, DependencyType::Call, LoweringStage::Monomorphized),
        Ok(true)
    );
    let _ = check_concrete_function_cycle_diagnostics(
        db,
        function_id,
        in_call_cycle,
        in_cost_cycle,
        false,
        &mut diagnostics,
    );
    diagnostics.build()
}

/// Stateful collector for iterative bounded concrete cycle lowering diagnostics.
struct ConcreteCycleDiagnosticsCollector<'db> {
    db: &'db dyn Database,
    diagnostics: DiagnosticsBuilder<'db, LoweringDiagnostic<'db>>,
    visited: UnorderedHashSet<ids::ConcreteFunctionWithBodyId<'db>>,
    queued: UnorderedHashSet<ids::ConcreteFunctionWithBodyId<'db>>,
    pending_roots: VecDeque<(ids::ConcreteFunctionWithBodyId<'db>, Option<usize>)>,
    next_index: usize,
    index_map: UnorderedHashMap<ids::ConcreteFunctionWithBodyId<'db>, usize>,
    lowlink: UnorderedHashMap<ids::ConcreteFunctionWithBodyId<'db>, usize>,
    on_stack: UnorderedHashSet<ids::ConcreteFunctionWithBodyId<'db>>,
    tarjan_stack: Vec<ids::ConcreteFunctionWithBodyId<'db>>,
    dfs_stack: Vec<ConcreteCallDfsFrame<'db>>,
    discovery_nodes: Vec<DiscoveryNode<'db>>,
    discovery_of: UnorderedHashMap<ids::ConcreteFunctionWithBodyId<'db>, Option<usize>>,
    poly_recursive_visits: UnorderedHashMap<ids::FunctionWithBodyId<'db>, usize>,
    coupon_nodes: OrderedHashSet<ids::ConcreteFunctionWithBodyId<'db>>,
    checked_cost_cycle: UnorderedHashSet<ids::ConcreteFunctionWithBodyId<'db>>,
    cost_checked_visited_len: usize,
}

/// DFS frame for iterative Tarjan SCC over `Monomorphized` call edges.
struct ConcreteCallDfsFrame<'db> {
    func: ids::ConcreteFunctionWithBodyId<'db>,
    discovery_parent: Option<usize>,
    neighbors: Vec<ids::ConcreteFunctionWithBodyId<'db>>,
    next_idx: usize,
}

impl<'db> ConcreteCycleDiagnosticsCollector<'db> {
    fn new(
        db: &'db dyn Database,
        roots: impl IntoIterator<Item = ids::ConcreteFunctionWithBodyId<'db>>,
    ) -> Self {
        let mut collector = Self {
            db,
            diagnostics: DiagnosticsBuilder::default(),
            visited: Default::default(),
            queued: Default::default(),
            pending_roots: VecDeque::new(),
            next_index: 0,
            index_map: Default::default(),
            lowlink: Default::default(),
            on_stack: Default::default(),
            tarjan_stack: Vec::new(),
            dfs_stack: Vec::new(),
            discovery_nodes: Vec::new(),
            discovery_of: Default::default(),
            poly_recursive_visits: Default::default(),
            coupon_nodes: Default::default(),
            checked_cost_cycle: Default::default(),
            cost_checked_visited_len: 0,
        };
        for root in roots {
            if !matches!(root.long(db), ConcreteFunctionWithBodyLongId::Specialized(_))
                && collector.queued.insert(root)
            {
                collector.pending_roots.push_back((root, None));
            }
        }
        collector
    }

    fn enqueue_root(
        &mut self,
        target: ids::ConcreteFunctionWithBodyId<'db>,
        parent: Option<usize>,
    ) {
        if !self.visited.contains(&target)
            && !self.index_map.contains_key(&target)
            && !matches!(target.long(self.db), ConcreteFunctionWithBodyLongId::Specialized(_))
            && can_discover(
                self.db,
                target,
                parent,
                &self.discovery_nodes,
                &self.poly_recursive_visits,
            )
            && self.queued.insert(target)
        {
            self.pending_roots.push_back((target, parent));
        }
    }

    fn push_node(&mut self, func: ids::ConcreteFunctionWithBodyId<'db>, parent: Option<usize>) {
        let idx = self.next_index;
        self.next_index += 1;
        self.index_map.insert(func, idx);
        self.lowlink.insert(func, idx);
        self.tarjan_stack.push(func);
        self.on_stack.insert(func);

        let generic_id = func.generic(self.db);
        let node_discovery = if has_generic_args(self.db, func)
            && let Some(gen_id) = generic_id
        {
            let id = self.discovery_nodes.len();
            self.discovery_nodes.push(DiscoveryNode { generic_id: gen_id, parent });
            Some(id)
        } else {
            parent
        };
        self.discovery_of.insert(func, node_discovery);

        let mut neighbors = Vec::new();
        if let Ok(callees) =
            self.db.lowered_direct_callees(func, DependencyType::Call, LoweringStage::Monomorphized)
        {
            for callee in callees {
                if let Ok(Some(body)) = callee.body(self.db) {
                    if !matches!(body.long(self.db), ConcreteFunctionWithBodyLongId::Specialized(_))
                    {
                        neighbors.push(body);
                    }
                } else if let Ok(Some(coupon_body)) = extract_coupon_function(self.db, *callee) {
                    self.coupon_nodes.insert(func);
                    self.enqueue_root(coupon_body, node_discovery);
                }
            }
        }

        if let Some(gen_id) = generic_id
            && let Ok(bc) = self.db.borrow_check(gen_id)
            && !bc.block_extra_calls.is_empty()
            && let Ok(lowered) = self.db.function_with_body_lowering(gen_id)
            && let Ok(substitution) = func.substitution(self.db)
        {
            for (block_id, _) in lowered.blocks.iter() {
                if let Some(extra_calls) = bc.block_extra_calls.get(&block_id) {
                    for extra_call in extra_calls {
                        if let Ok(concretized) =
                            concretize_function(self.db, &substitution, *extra_call)
                            && let Ok(Some(body)) = concretized.body(self.db)
                        {
                            self.enqueue_root(body, node_discovery);
                        }
                    }
                }
            }
        }

        self.dfs_stack.push(ConcreteCallDfsFrame {
            func,
            discovery_parent: node_discovery,
            neighbors,
            next_idx: 0,
        });
    }

    fn process_call_scc(
        &mut self,
        v: ids::ConcreteFunctionWithBodyId<'db>,
        popped_neighbors: &[ids::ConcreteFunctionWithBodyId<'db>],
    ) {
        let mut scc = Vec::new();
        while let Some(node) = self.tarjan_stack.pop() {
            self.on_stack.remove(&node);
            self.visited.insert(node);
            scc.push(node);
            if node == v {
                break;
            }
        }
        let in_call_cycle = scc.len() > 1 || popped_neighbors.contains(&v);
        if !in_call_cycle {
            return;
        }
        let scc_cost_cycle: UnorderedHashSet<_> = if self.db.flag_add_withdraw_gas() {
            if scc.len() == 1 {
                self.db
                    .lowered_direct_callees_with_body(
                        v,
                        DependencyType::Cost,
                        LoweringStage::Monomorphized,
                    )
                    .is_ok_and(|callees| callees.contains(&v))
                    .then_some(v)
                    .into_iter()
                    .collect()
            } else {
                let scc_set: UnorderedHashSet<_> = scc.iter().copied().collect();
                find_bounded_cost_cycle_members(self.db, scc.iter().copied(), &scc_set)
                    .into_iter()
                    .collect()
            }
        } else {
            Default::default()
        };
        for &member in &scc {
            let in_cost_cycle =
                scc_cost_cycle.contains(&member) && self.checked_cost_cycle.insert(member);
            let parent = self.discovery_of.get(&member).copied().flatten();
            for extra in check_concrete_function_cycle_diagnostics(
                self.db,
                member,
                true,
                in_cost_cycle,
                true,
                &mut self.diagnostics,
            ) {
                self.enqueue_root(extra, parent);
            }
        }
    }

    fn run(mut self) -> Diagnostics<'db, LoweringDiagnostic<'db>> {
        loop {
            while let Some((root, root_parent)) = self.pending_roots.pop_front() {
                if self.visited.contains(&root)
                    || self.index_map.contains_key(&root)
                    || matches!(root.long(self.db), ConcreteFunctionWithBodyLongId::Specialized(_))
                    || !admit_discovery(
                        self.db,
                        root,
                        root_parent,
                        &self.discovery_nodes,
                        &mut self.poly_recursive_visits,
                    )
                {
                    continue;
                }
                self.push_node(root, root_parent);

                while let Some(frame) = self.dfs_stack.last_mut() {
                    let v = frame.func;
                    let v_discovery = frame.discovery_parent;
                    if frame.next_idx < frame.neighbors.len() {
                        let w = frame.neighbors[frame.next_idx];
                        frame.next_idx += 1;
                        if self.visited.contains(&w) {
                            continue;
                        }
                        if !self.index_map.contains_key(&w) {
                            if !admit_discovery(
                                self.db,
                                w,
                                v_discovery,
                                &self.discovery_nodes,
                                &mut self.poly_recursive_visits,
                            ) {
                                continue;
                            }
                            self.push_node(w, v_discovery);
                        } else if self.on_stack.contains(&w) {
                            let w_idx = self.index_map[&w];
                            let v_low = self.lowlink.get_mut(&v).unwrap();
                            if w_idx < *v_low {
                                *v_low = w_idx;
                            }
                        }
                    } else {
                        let popped = self.dfs_stack.pop().unwrap();
                        let v_low = self.lowlink[&v];
                        if let Some(parent) = self.dfs_stack.last() {
                            let parent_low = self.lowlink.get_mut(&parent.func).unwrap();
                            if v_low < *parent_low {
                                *parent_low = v_low;
                            }
                        }
                        if v_low == self.index_map[&v] {
                            self.process_call_scc(v, &popped.neighbors);
                        }
                    }
                }
            }

            if self.db.flag_add_withdraw_gas()
                && !self.coupon_nodes.is_empty()
                && self.visited.len() > self.cost_checked_visited_len
            {
                self.cost_checked_visited_len = self.visited.len();
                let cost_members = find_bounded_cost_cycle_members(
                    self.db,
                    self.coupon_nodes.iter().copied(),
                    &self.visited,
                );
                for member in cost_members {
                    if self.checked_cost_cycle.insert(member) {
                        let parent = self.discovery_of.get(&member).copied().flatten();
                        for extra in check_concrete_function_cycle_diagnostics(
                            self.db,
                            member,
                            false,
                            true,
                            true,
                            &mut self.diagnostics,
                        ) {
                            self.enqueue_root(extra, parent);
                        }
                    }
                }
            }

            if self.pending_roots.is_empty() {
                break;
            }
        }

        self.diagnostics.build()
    }
}

/// Iteratively collects concrete cycle lowering diagnostics reachable from `roots` using bounded
/// iterative Tarjan SCCs over `Monomorphized` call and cost edges, while also queueing coupon
/// targets and concretized borrow-check/withdraw-gas parameter destructor callees under the same
/// polymorphic recursion bound.
fn collect_concrete_lowering_diagnostics<'db>(
    db: &'db dyn Database,
    roots: impl IntoIterator<Item = ids::ConcreteFunctionWithBodyId<'db>>,
) -> Diagnostics<'db, LoweringDiagnostic<'db>> {
    ConcreteCycleDiagnosticsCollector::new(db, roots).run()
}

/// Query implementation of [LoweringGroup::concrete_function_lowering_diagnostics].
#[salsa::tracked(returns(clone))]
fn concrete_function_lowering_diagnostics<'db>(
    db: &'db dyn Database,
    function_id: ids::ConcreteFunctionWithBodyId<'db>,
) -> Diagnostics<'db, LoweringDiagnostic<'db>> {
    collect_concrete_lowering_diagnostics(db, [function_id])
}

/// Collects all non-generic free functions and valid fully-concrete non-generic impl methods in
/// `module_id` (including macro-call submodules) as concrete diagnostic roots.
fn collect_module_concrete_roots<'db>(
    db: &'db dyn Database,
    module_id: ModuleId<'db>,
    roots: &mut Vec<ids::ConcreteFunctionWithBodyId<'db>>,
) {
    let Ok(module_data) = module_id.module_data(db) else {
        return;
    };
    for item in module_data.items(db).iter() {
        match item {
            ModuleItemId::FreeFunction(free_function) => {
                if let Some(concrete_fn) =
                    ConcreteFunctionWithBodyId::from_no_generics_free(db, *free_function)
                {
                    roots.push(concrete_fn);
                }
            }
            ModuleItemId::Impl(impl_def_id) => {
                if db.impl_semantic_declaration_diagnostics(*impl_def_id).check_error_free().is_ok()
                    && db
                        .impl_semantic_definition_diagnostics(*impl_def_id)
                        .check_error_free()
                        .is_ok()
                    && db.impl_def_generic_params(*impl_def_id).is_ok_and(|p| p.is_empty())
                    && let Ok(concrete_trait) = db.impl_def_concrete_trait(*impl_def_id)
                    && concrete_trait.is_fully_concrete(db)
                    && let Ok(trait_funcs) = db.trait_functions(concrete_trait.trait_id(db))
                {
                    let concrete_impl_id = semantic::ConcreteImplLongId {
                        impl_def_id: *impl_def_id,
                        generic_args: vec![],
                    }
                    .intern(db);
                    for trait_func in trait_funcs.values() {
                        let function_body = match concrete_impl_id
                            .get_impl_function(db, *trait_func)
                        {
                            Ok(Some(impl_func))
                                if db
                                    .impl_function_generic_params(impl_func)
                                    .is_ok_and(|p| p.is_empty()) =>
                            {
                                semantic::items::functions::ImplFunctionBodyId::Impl(impl_func)
                            }
                            Ok(None)
                                if matches!(db.trait_function_body(*trait_func), Ok(Some(_)))
                                    && db
                                        .trait_function_generic_params(*trait_func)
                                        .is_ok_and(|p| p.is_empty()) =>
                            {
                                semantic::items::functions::ImplFunctionBodyId::Trait(*trait_func)
                            }
                            _ => continue,
                        };
                        let concrete_fn = ConcreteFunctionWithBodyId::from_semantic(
                            db,
                            semantic::items::functions::ConcreteFunctionWithBody {
                                generic_function:
                                    semantic::items::functions::GenericFunctionWithBodyId::Impl(
                                        semantic::items::functions::ImplGenericFunctionWithBodyId {
                                            concrete_impl_id,
                                            function_body,
                                        },
                                    ),
                                generic_args: vec![],
                            }
                            .intern(db),
                        );
                        roots.push(concrete_fn);
                    }
                }
            }
            _ => {}
        }
    }
    if let Ok(macro_calls) = db.module_macro_calls_ids(module_id) {
        for macro_call in macro_calls.iter() {
            if let Ok(macro_module_id) = db.macro_call_module_id(*macro_call) {
                collect_module_concrete_roots(db, macro_module_id, roots);
            }
        }
    }
}

/// Query implementation of [LoweringGroup::crate_concrete_lowering_diagnostics].
#[salsa::tracked(returns(clone))]
fn crate_concrete_lowering_diagnostics<'db>(
    db: &'db dyn Database,
    _tracked: Tracked,
    crate_id: CrateId<'db>,
) -> Diagnostics<'db, LoweringDiagnostic<'db>> {
    let mut roots = Vec::new();
    for module_id in db.crate_modules(crate_id).iter() {
        collect_module_concrete_roots(db, *module_id, &mut roots);
    }
    collect_concrete_lowering_diagnostics(db, roots)
}

#[salsa::tracked(returns(clone))]
fn semantic_function_with_body_lowering_diagnostics<'db>(
    db: &'db dyn Database,
    _tracked: Tracked,
    semantic_function_id: defs::ids::FunctionWithBodyId<'db>,
) -> Maybe<Diagnostics<'db, LoweringDiagnostic<'db>>> {
    let mut diagnostics = DiagnosticsBuilder::default();

    if let Ok(multi_lowering) = db.priv_function_with_body_multi_lowering(semantic_function_id) {
        let function_id = ids::FunctionWithBodyLongId::Semantic(semantic_function_id).intern(db);
        diagnostics.extend(db.function_with_body_lowering_diagnostics(function_id));
        for (key, _) in multi_lowering.generated_lowerings.iter() {
            let function_id =
                ids::FunctionWithBodyLongId::Generated { parent: semantic_function_id, key: *key }
                    .intern(db);
            diagnostics.extend(db.function_with_body_lowering_diagnostics(function_id));
        }
    }

    Ok(diagnostics.build())
}

#[salsa::tracked(returns(clone))]
fn module_lowering_diagnostics<'db>(
    db: &'db dyn Database,
    _tracked: Tracked,
    module_id: ModuleId<'db>,
) -> Maybe<Diagnostics<'db, LoweringDiagnostic<'db>>> {
    let mut diagnostics = DiagnosticsBuilder::default();
    for item in module_id.module_data(db)?.items(db).iter() {
        match item {
            ModuleItemId::FreeFunction(free_function) => {
                let function_id = defs::ids::FunctionWithBodyId::Free(*free_function);
                diagnostics
                    .extend(db.semantic_function_with_body_lowering_diagnostics(function_id)?);
            }
            ModuleItemId::Constant(_) => {}
            ModuleItemId::Submodule(_) => {}
            ModuleItemId::Use(_) => {}
            ModuleItemId::Struct(_) => {}
            ModuleItemId::Enum(_) => {}
            ModuleItemId::TypeAlias(_) => {}
            ModuleItemId::ImplAlias(_) => {}
            ModuleItemId::Trait(trait_id) => {
                for trait_func in db.trait_functions(*trait_id)?.values() {
                    if matches!(db.trait_function_body(*trait_func), Ok(Some(_))) {
                        let function_id = defs::ids::FunctionWithBodyId::Trait(*trait_func);
                        diagnostics.extend(
                            db.semantic_function_with_body_lowering_diagnostics(function_id)?,
                        );
                    }
                }
            }
            ModuleItemId::Impl(impl_def_id) => {
                for impl_func in db.impl_functions(*impl_def_id)?.values() {
                    let function_id = defs::ids::FunctionWithBodyId::Impl(*impl_func);
                    diagnostics
                        .extend(db.semantic_function_with_body_lowering_diagnostics(function_id)?);
                }
            }
            ModuleItemId::ExternType(_) => {}
            ModuleItemId::ExternFunction(_) => {}
            ModuleItemId::MacroDeclaration(_) => {}
        }
    }
    for macro_call in db.module_macro_calls_ids(module_id)?.iter() {
        if let Ok(macro_module_id) = db.macro_call_module_id(*macro_call)
            && let Ok(lowering_diags) = db.module_lowering_diagnostics(macro_module_id)
        {
            diagnostics.extend(lowering_diags);
        }
    }
    Ok(diagnostics.build())
}

#[salsa::tracked(returns(clone))]
fn file_lowering_diagnostics<'db>(
    db: &'db dyn Database,
    file_id: FileId<'db>,
) -> Maybe<Diagnostics<'db, LoweringDiagnostic<'db>>> {
    let mut diagnostics = DiagnosticsBuilder::default();
    for module_id in db.file_modules(file_id)?.iter().copied() {
        if let Ok(module_diagnostics) = db.module_lowering_diagnostics(module_id) {
            diagnostics.extend(module_diagnostics)
        }
    }
    Ok(diagnostics.build())
}

#[salsa::tracked(returns(copy))]
fn type_size<'db>(db: &'db dyn Database, ty: TypeId<'db>) -> usize {
    match ty.long(db) {
        TypeLongId::Concrete(concrete_type_id) => match concrete_type_id {
            ConcreteTypeId::Struct(struct_id) => db
                .concrete_struct_members(*struct_id)
                .unwrap()
                .iter()
                .map(|(_, member)| db.type_size(member.ty))
                .sum::<usize>(),
            ConcreteTypeId::Enum(enum_id) => {
                1 + db
                    .concrete_enum_variants(*enum_id)
                    .unwrap()
                    .into_iter()
                    .map(|variant| db.type_size(variant.ty))
                    .max()
                    .unwrap_or_default()
            }
            ConcreteTypeId::Extern(extern_id) => {
                match extern_id.extern_type_id(db).name(db).long(db).as_str() {
                    "Array" | "SquashedFelt252Dict" | "EcPoint" => 2,
                    "EcState" => 3,
                    "Uint128MulGuarantee" => 4,
                    _ => 1,
                }
            }
        },
        TypeLongId::Tuple(types) => types.iter().map(|ty| db.type_size(*ty)).sum::<usize>(),
        TypeLongId::Snapshot(ty) => db.type_size(*ty),
        TypeLongId::FixedSizeArray { type_id, size } => {
            db.type_size(*type_id)
                * size.to_int(db).expect("Expected ConstValue::Int for size").to_usize().unwrap()
        }
        TypeLongId::Closure(closure_ty) => {
            closure_ty.captured_types.iter().map(|ty| db.type_size(*ty)).sum()
        }
        TypeLongId::Coupon(_) => 0,
        TypeLongId::GenericParameter(_)
        | TypeLongId::Var(_)
        | TypeLongId::NumericLiteral(_)
        | TypeLongId::ImplType(_)
        | TypeLongId::Missing(_) => {
            panic!("Function should only be called with fully concrete types")
        }
    }
}

#[salsa::tracked(returns(copy))]
fn estimate_size<'db>(
    db: &'db dyn Database,
    function_id: ConcreteFunctionWithBodyId<'db>,
) -> Maybe<isize> {
    let code_size_estimator = lowering_group_input(db).code_size_estimator(db);
    if let Some(estimator) = code_size_estimator {
        estimator(db, function_id)
    } else {
        // Calling fallback approximated size heuristic.
        let lowered = db.lowered_body(function_id, LoweringStage::PostBaseline)?;
        Ok(ApproxCasmInlineWeight::new(db, lowered).lowered_weight(lowered))
    }
}
