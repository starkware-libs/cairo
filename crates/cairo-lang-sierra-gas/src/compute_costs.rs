use std::ops::{Add, Sub};

use cairo_lang_sierra::algorithm::topological_order::reverse_topological_ordering;
use cairo_lang_sierra::extensions::gas::{BuiltinCostsType, CostTokenMap, CostTokenType};
use cairo_lang_sierra::ids::ConcreteLibfuncId;
use cairo_lang_sierra::program::{BranchInfo, Invocation, Program, Statement, StatementIdx};
use cairo_lang_utils::casts::IntoOrPanic;
use cairo_lang_utils::collection_arithmetics::{AddCollection, SubCollection};
use cairo_lang_utils::iterators::zip_eq3;
use cairo_lang_utils::ordered_hash_map::OrderedHashMap;
use cairo_lang_utils::small_ordered_map::Entry;
use itertools::zip_eq;

use crate::CostError;
use crate::gas_info::GasInfo;
use crate::objects::{BranchCost, BranchCostSign, ConstCost, PreCost, WithdrawGasBranchInfo};

type VariableValues = OrderedHashMap<(StatementIdx, CostTokenType), i64>;

/// A trait for the cost type (either [PreCost] for pre-cost computation, or `i32` for the post-cost
/// computation).
pub trait CostTypeTrait: std::fmt::Debug + Default + Clone + Eq {
    /// Computes the addition of `self` and `other`.
    fn add_with(self, other: &Self) -> Self;

    /// Computes the subtraction of `self` and `other`.
    fn sub_with(self, other: &Self) -> Self;

    /// Computes the minimum of `self` and `other`.
    fn min_with(self, other: &Self) -> Self;

    /// Computes the maximum of `self` and `other`.
    fn max_with(self, other: &Self) -> Self;

    /// Returns the value where all negatives values are replaced with 0.
    fn rectify(self) -> Self;
}

impl CostTypeTrait for i32 {
    fn add_with(self, other: &Self) -> Self {
        self + *other
    }

    fn sub_with(self, other: &Self) -> Self {
        self - *other
    }

    fn min_with(self, other: &Self) -> Self {
        std::cmp::min(self, *other)
    }

    fn max_with(self, other: &Self) -> Self {
        std::cmp::max(self, *other)
    }

    fn rectify(self) -> Self {
        std::cmp::max(self, 0)
    }
}

impl CostTypeTrait for ConstCost {
    fn add_with(self, other: &Self) -> Self {
        ConstCost {
            steps: self.steps + other.steps,
            holes: self.holes + other.holes,
            range_checks: self.range_checks + other.range_checks,
            range_checks96: self.range_checks96 + other.range_checks96,
        }
    }

    fn sub_with(self, other: &Self) -> Self {
        ConstCost {
            steps: self.steps - other.steps,
            holes: self.holes - other.holes,
            range_checks: self.range_checks - other.range_checks,
            range_checks96: self.range_checks96 - other.range_checks96,
        }
    }

    fn min_with(self, other: &Self) -> Self {
        ConstCost {
            steps: std::cmp::min(self.steps, other.steps),
            holes: std::cmp::min(self.holes, other.holes),
            range_checks: std::cmp::min(self.range_checks, other.range_checks),
            range_checks96: std::cmp::min(self.range_checks96, other.range_checks96),
        }
    }

    fn max_with(self, other: &Self) -> Self {
        ConstCost {
            steps: std::cmp::max(self.steps, other.steps),
            holes: std::cmp::max(self.holes, other.holes),
            range_checks: std::cmp::max(self.range_checks, other.range_checks),
            range_checks96: std::cmp::max(self.range_checks96, other.range_checks96),
        }
    }

    fn rectify(self) -> Self {
        ConstCost {
            steps: std::cmp::max(self.steps, 0),
            holes: std::cmp::max(self.holes, 0),
            range_checks: std::cmp::max(self.range_checks, 0),
            range_checks96: std::cmp::max(self.range_checks96, 0),
        }
    }
}

impl CostTypeTrait for PreCost {
    fn add_with(self, other: &Self) -> Self {
        PreCost(self.0.add_collection(other.0.iter().map(|(k, v)| (*k, *v))))
    }

    fn sub_with(self, other: &Self) -> Self {
        PreCost(self.0.sub_collection(other.0.iter().map(|(k, v)| (*k, *v))))
    }

    fn min_with(mut self, other: &Self) -> Self {
        self.0.retain(|k, v1| {
            let Some(v2) = other.0.get(k) else {
                return false;
            };
            *v1 = std::cmp::min(*v1, *v2);
            true
        });
        self
    }

    fn max_with(mut self, other: &Self) -> Self {
        for (token_type, val) in other.0.iter() {
            match self.0.entry(*token_type) {
                Entry::Vacant(e) => {
                    e.insert(*val);
                }
                Entry::Occupied(mut e) => {
                    let new_val = std::cmp::max(*e.get(), *val);
                    e.insert(new_val);
                }
            }
        }
        self
    }

    fn rectify(mut self) -> Self {
        self.0.retain(|_k, v| *v > 0);
        self
    }
}

/// Computes the [GasInfo] for a given program.
///
/// The `specific_cost_context` argument controls whether the computation is pre-cost or post-cost.
pub fn compute_costs<
    CostType: CostTypeTrait,
    SpecificCostContext: SpecificCostContextTrait<CostType>,
>(
    program: &Program,
    get_cost_fn: &impl Fn(&ConcreteLibfuncId) -> Vec<BranchCost>,
    specific_cost_context: &SpecificCostContext,
    enforced_wallet_values: &OrderedHashMap<StatementIdx, CostType>,
) -> Result<GasInfo, CostError> {
    let mut context = CostContext {
        program,
        branch_costs: Vec::with_capacity(program.statements.len()),
        enforced_wallet_values,
        costs: Default::default(),
        target_values: Default::default(),
    };
    for statement in &program.statements {
        context.branch_costs.push(match statement {
            Statement::Invocation(invocation) => get_cost_fn(&invocation.libfunc_id),
            Statement::Return(_) => vec![],
        });
    }

    let prepare_wallet_order = context.prepare_wallet_order()?;
    context.prepare_wallet(&prepare_wallet_order, specific_cost_context);

    // Compute the excess cost and the corresponding target value for each statement.
    context.target_values = context.compute_target_values(specific_cost_context)?;

    // Recompute the wallet values for each statement, after setting the target values.
    context.prepare_wallet(&prepare_wallet_order, specific_cost_context);

    // Check that enforcing the wallet values succeeded.
    for (idx, value) in enforced_wallet_values.iter() {
        if context.wallet_at_ex(*idx, false).value != *value {
            return Err(CostError::EnforceWalletValueFailed(*idx));
        }
    }

    let mut variable_values = VariableValues::default();
    for i in 0..program.statements.len() {
        analyze_gas_statements(
            &context,
            specific_cost_context,
            StatementIdx(i),
            &mut variable_values,
        )?;
    }

    let function_costs = program
        .funcs
        .iter()
        .map(|func| {
            let res = SpecificCostContext::to_cost_map(context.wallet_at(func.entry_point).value);
            (func.id.clone(), res)
        })
        .collect();

    Ok(GasInfo { variable_values, function_costs })
}

/// Returns the statements whose wallet value is needed by
/// [get_branch_requirements].
fn get_branch_requirements_dependencies(
    idx: StatementIdx,
    invocation: &Invocation,
    libfunc_cost: &[BranchCost],
) -> Vec<StatementIdx> {
    let mut res = vec![];
    // Adds to the result if not already in it.
    // Since rather small - more efficient using a Vec than a Map.
    let mut add_to_res = |idx| {
        if !res.contains(&idx) {
            res.push(idx);
        }
    };
    for (branch_info, branch_cost) in zip_eq(&invocation.branches, libfunc_cost) {
        match branch_cost {
            BranchCost::FunctionCost { const_cost: _, function, sign: _ } => {
                add_to_res(function.entry_point);
            }
            BranchCost::WithdrawGas(WithdrawGasBranchInfo {
                success: true,
                with_builtin_costs: _,
            }) => {
                // If withdraw_gas succeeds, we don't need to take future_wallet_value into account,
                // so we simply return.
                continue;
            }
            _ => {}
        }
        add_to_res(idx.next(branch_info.target));
    }
    res
}

/// Returns the required value for the wallet for each branch.
///
/// Rectify (see [CostTypeTrait::rectify]) is needed in case the branch cost is negative
/// (e.g., in `coupon_refund`).
fn get_branch_requirements<
    'a,
    CostType: CostTypeTrait,
    SpecificCostContext: SpecificCostContextTrait<CostType>,
>(
    specific_context: &'a SpecificCostContext,
    wallet_at_fn: &'a impl Fn(StatementIdx) -> WalletInfo<CostType>,
    idx: StatementIdx,
    invocation: &'a Invocation,
    libfunc_cost: &'a [BranchCost],
    rectify: bool,
) -> impl ExactSizeIterator<Item = WalletInfo<CostType>> + 'a {
    zip_eq(&invocation.branches, libfunc_cost).map(move |(branch_info, branch_cost)| {
        let res =
            specific_context.get_branch_requirement(wallet_at_fn, idx, branch_info, branch_cost);
        if rectify { res.rectify() } else { res }
    })
}

/// For every `branch_align`, `withdraw_gas`, `redeposit_gas` and `coupon_refund` statements,
/// computes the required variables.
///
/// * For `branch_align` this is the amount of cost *reduced* from the wallet.
/// * For `withdraw_gas` this is the amount that should be withdrawn and added to the wallet.
/// * For `redeposit_gas` this is the amount that should be redeposited and removed from the wallet.
/// * For `coupon_refund` this is the amount that should be refunded and removed from the wallet.
fn analyze_gas_statements<
    CostType: CostTypeTrait,
    SpecificCostContext: SpecificCostContextTrait<CostType>,
>(
    context: &CostContext<'_, CostType>,
    specific_context: &SpecificCostContext,
    idx: StatementIdx,
    variable_values: &mut VariableValues,
) -> Result<(), CostError> {
    let Statement::Invocation(invocation) = &context.program.get_statement(idx).unwrap() else {
        return Ok(());
    };
    let libfunc_cost = &context.branch_costs[idx.0];
    let wallet_at_fn = &|statement_idx: StatementIdx| context.wallet_at(statement_idx);
    let branch_requirements = get_branch_requirements(
        specific_context,
        wallet_at_fn,
        idx,
        invocation,
        libfunc_cost,
        false,
    );

    let wallet_value = context.wallet_at(idx).value;

    for (branch_info, branch_cost, branch_requirement) in
        zip_eq3(&invocation.branches, libfunc_cost, branch_requirements)
    {
        if let BranchCost::WithdrawGas(WithdrawGasBranchInfo { success: true, .. }) = branch_cost {
            // Note that `idx.next(&branch_info.target)` is indeed branch align due to
            // `ProgramRegistry::validate`.
            let branch_align_idx = idx.next(branch_info.target);
            let withdrawal = specific_context.get_gas_withdrawal(
                idx,
                branch_cost,
                &wallet_value,
                context.wallet_at(branch_align_idx).value,
            )?;
            for (token_type, amount) in SpecificCostContext::into_full_cost_iter(withdrawal) {
                assert_eq!(
                    variable_values.insert((idx, token_type), std::cmp::max(amount, 0)),
                    None
                );

                assert_eq!(
                    variable_values
                        .insert((branch_align_idx, token_type), std::cmp::max(-amount, 0)),
                    None
                );
            }
        } else if let BranchCost::RedepositGas = branch_cost {
            let cost = wallet_value.clone().sub_with(&branch_requirement.value);
            for (token_type, amount) in SpecificCostContext::into_full_cost_iter(cost) {
                assert_eq!(variable_values.insert((idx, token_type), amount), None);
            }
        } else if let BranchCost::GetUnspentGas = branch_cost {
            for (token_type, amount) in
                SpecificCostContext::into_full_cost_iter(wallet_value.clone())
            {
                assert_eq!(variable_values.insert((idx, token_type), amount), None);
            }
        } else if let BranchCost::FunctionCost { sign: BranchCostSign::Add, .. } = branch_cost {
            // If the refund can be fully used, the wallet value will be the same as
            // `branch_requirement`. Otherwise, wallet value will be zero and the difference
            // should be registered in the refund variables.
            let cost = wallet_value.clone().sub_with(&branch_requirement.value);
            for (token_type, amount) in SpecificCostContext::into_full_cost_iter(cost) {
                assert_eq!(variable_values.insert((idx, token_type), amount), None);
            }
        } else if invocation.branches.len() > 1 {
            let cost = wallet_value.clone().sub_with(&branch_requirement.value);
            for (token_type, amount) in SpecificCostContext::into_full_cost_iter(cost) {
                assert_eq!(
                    variable_values.insert((idx.next(branch_info.target), token_type), amount),
                    None
                );
            }
        }
    }
    Ok(())
}

pub trait SpecificCostContextTrait<CostType: CostTypeTrait> {
    /// Converts a `CostType` to a [OrderedHashMap] from [CostTokenType] to i64.
    fn to_cost_map(cost: CostType) -> CostTokenMap<i64>;

    /// Converts a `CostType` to a [OrderedHashMap] from [CostTokenType] to i64.
    /// All relevant [CostTokenType] are included (even if their value is 0).
    fn into_full_cost_iter(cost: CostType) -> impl Iterator<Item = (CostTokenType, i64)>;

    /// Computes the value that should be withdrawn and added to the wallet.
    fn get_gas_withdrawal(
        &self,
        idx: StatementIdx,
        branch_cost: &BranchCost,
        wallet_value: &CostType,
        future_wallet_value: CostType,
    ) -> Result<CostType, CostError>;

    /// Returns the required value for the wallet for a single branch.
    fn get_branch_requirement(
        &self,
        wallet_at_fn: &impl Fn(StatementIdx) -> WalletInfo<CostType>,
        idx: StatementIdx,
        branch_info: &BranchInfo,
        branch_cost: &BranchCost,
    ) -> WalletInfo<CostType>;
}

/// The information about the wallet value at a given statement.
#[derive(Clone, Debug, Default)]
pub struct WalletInfo<CostType: CostTypeTrait> {
    /// The minimum wallet value before executing the statement.
    value: CostType,
}

impl<CostType: CostTypeTrait> WalletInfo<CostType> {
    /// Computes the wallet value of a statement, given the wallet values of its branches.
    ///
    /// `target_value` is the target value for this statement. See [CostContext::target_values].
    fn merge(
        branch_costs: &[BranchCost],
        branches: impl ExactSizeIterator<Item = Self>,
        target_value: Option<&CostType>,
    ) -> Self {
        let n_branches = branches.len();
        let mut max_value = branches
            .map(|wallet_info| wallet_info.value)
            .reduce(|a, b| a.max_with(&b))
            .unwrap_or_default();

        // If there are multiple branches, there must be a branch_align in each of them, which
        // can be used to increase the wallet value up to the target value.
        let is_branch_align = n_branches > 1;
        // If this is `redeposit_gas`, the wallet value can be increased up to the target value,
        // by redepositing the difference.
        let is_redeposit = matches!(branch_costs[..], [BranchCost::RedepositGas]);

        if (is_branch_align || is_redeposit)
            && let Some(target_value) = target_value
        {
            // If the target value is greater than the maximum value of the branches, use the target
            // value.
            max_value = max_value.max_with(target_value);
        }

        WalletInfo { value: max_value }
    }

    /// See [CostTypeTrait::rectify].
    fn rectify(self) -> Self {
        Self { value: self.value.rectify() }
    }
}

/// Implements a cast from CostType to WalletInfo.
impl<CostType: CostTypeTrait> From<CostType> for WalletInfo<CostType> {
    fn from(value: CostType) -> Self {
        WalletInfo { value }
    }
}

/// Helper struct for computing the wallet value at each statement.
struct CostContext<'a, CostType: CostTypeTrait> {
    /// The Sierra program.
    program: &'a Program,
    /// The branch costs per statement.
    branch_costs: Vec<Vec<BranchCost>>,
    /// A map from statement index to an enforced wallet value. For example, some functions
    /// may have a required cost, in this case the functions entry points should have a predefined
    /// wallet value.
    enforced_wallet_values: &'a OrderedHashMap<StatementIdx, CostType>,
    /// The cost before executing a Sierra statement.
    costs: Vec<WalletInfo<CostType>>,
    /// A partial map from StatementIdx to a requested lower bound on the wallet value.
    target_values: Vec<CostType>,
}
impl<CostType: CostTypeTrait> CostContext<'_, CostType> {
    /// Returns the required value in the wallet before executing statement `idx`.
    ///
    /// Assumes that [Self::prepare_wallet] was called before.
    ///
    /// For `branch_align` the function returns the result as if the alignment is zero (since the
    /// alignment is not known at this point).
    fn wallet_at(&self, idx: StatementIdx) -> WalletInfo<CostType> {
        self.wallet_at_ex(idx, true)
    }

    /// Extended version of [Self::wallet_at].
    ///
    /// If `with_enforced_values` is `true`, the enforced wallet values are used if set.
    fn wallet_at_ex(&self, idx: StatementIdx, with_enforced_values: bool) -> WalletInfo<CostType> {
        if with_enforced_values
            && let Some(enforced_wallet_value) = self.enforced_wallet_values.get(&idx)
        {
            // If there is an enforced value, use it.
            return WalletInfo::from(enforced_wallet_value.clone());
        }

        self.costs[idx.0].clone()
    }

    /// Prepares the values for [Self::wallet_at].
    fn prepare_wallet<SpecificCostContext: SpecificCostContextTrait<CostType>>(
        &mut self,
        order: &[StatementIdx],
        specific_cost_context: &SpecificCostContext,
    ) {
        self.costs.resize(self.program.statements.len(), Default::default());
        for idx in order {
            // The computation of the dependencies was completed.
            self.costs[idx.0] = self.no_cache_compute_wallet_at(*idx, specific_cost_context);
        }
    }

    /// Returns the order for the preparation of the wallet values for [Self::prepare_wallet].
    fn prepare_wallet_order(&self) -> Result<Vec<StatementIdx>, CostError> {
        compute_reverse_topological_order(self.program.statements.len(), true, |current_idx| {
            match &self.program.get_statement(current_idx).unwrap() {
                Statement::Return(_) => {
                    // Return has no dependencies.
                    vec![]
                }
                Statement::Invocation(invocation) => get_branch_requirements_dependencies(
                    current_idx,
                    invocation,
                    &self.branch_costs[current_idx.0],
                ),
            }
        })
    }

    /// Helper function for `prepare_wallet()`.
    ///
    /// Assumes that the values were already computed for the dependencies.
    fn no_cache_compute_wallet_at<SpecificCostContext: SpecificCostContextTrait<CostType>>(
        &mut self,
        idx: StatementIdx,
        specific_cost_context: &SpecificCostContext,
    ) -> WalletInfo<CostType> {
        match &self.program.get_statement(idx).unwrap() {
            Statement::Return(_) => Default::default(),
            Statement::Invocation(invocation) => {
                let libfunc_cost = &self.branch_costs[idx.0];

                // For each branch, compute the required value for the wallet.
                let wallet_at_fn = &|statement_idx: StatementIdx| self.wallet_at(statement_idx);
                let branch_requirements = get_branch_requirements(
                    specific_cost_context,
                    wallet_at_fn,
                    idx,
                    invocation,
                    libfunc_cost,
                    true,
                );

                // The wallet value at the beginning of the statement is the maximal value
                // required by all the branches.
                WalletInfo::merge(libfunc_cost, branch_requirements, self.target_values.get(idx.0))
            }
        }
    }

    /// Computes the target value for each statement. Rerunning `prepare_wallet` with these
    /// target values will try to set the values of statements such as `branch_align`,
    /// `withdraw_gas` and `redeposit_gas` to achieve these targets.
    fn compute_target_values<SpecificCostContext: SpecificCostContextTrait<CostType>>(
        &self,
        specific_cost_context: &SpecificCostContext,
    ) -> Result<Vec<CostType>, CostError> {
        // Compute a reverse topological order of the statements.
        // Unlike `prepare_wallet`:
        // * function calls are not treated as edges and
        // * the success branches of `withdraw_gas` are treated as edges.
        //
        // Note, that we allow cycles, but the result may not be optimal in such a case.
        let rev_topological_order = compute_reverse_topological_order(
            self.program.statements.len(),
            false,
            |current_idx| {
                match self.program.get_statement(current_idx).unwrap() {
                    Statement::Return(_) => {
                        // Return has no dependencies.
                        vec![]
                    }
                    Statement::Invocation(invocation) => invocation
                        .branches
                        .iter()
                        .map(|branch_info| current_idx.next(branch_info.target))
                        .collect(),
                }
            },
        )?;

        // Compute the excess mapping - additional amount of cost that, if possible, should be
        // added to the wallet value.
        let mut excess = vec![None; self.program.statements.len()];
        // The set of statements for which the excess value was already finalized.
        let mut finalized_excess_statements = vec![false; self.program.statements.len()];

        for idx in rev_topological_order.iter().rev() {
            self.handle_excess_at(
                *idx,
                specific_cost_context,
                &mut excess,
                &mut finalized_excess_statements,
            )?;
        }

        // Compute the target value for each statement by adding the excess to the wallet value.
        Ok((0..self.program.statements.len())
            .map(|i| {
                let idx = StatementIdx(i);
                let original_wallet_value = self.wallet_at_ex(idx, false).value;
                original_wallet_value.add_with(&excess[i].take().unwrap_or_default())
            })
            .collect())
    }

    /// Handles the excess at the given statement by pushing it to the next statement(s).
    ///
    /// * `redeposit_gas` - consumes all the excess, as it can be redeposited.
    /// * `branch_align` - adds the difference to the excess, so that it will be possible by a
    ///   future `redeposit_gas`.
    /// * `withdraw_gas` - removes the planned withdrawal from the excess, so that the excess will
    ///   be used instead of a withdrawal.
    fn handle_excess_at<SpecificCostContext: SpecificCostContextTrait<CostType>>(
        &self,
        idx: StatementIdx,
        specific_cost_context: &SpecificCostContext,
        excess: &mut [Option<CostType>],
        finalized_excess_statements: &mut [bool],
    ) -> Result<(), CostError> {
        let wallet_value = self.wallet_at_ex(idx, false).value;

        if let Some(enforced_wallet_value) = self.enforced_wallet_values.get(&idx) {
            // No excess is expected at statement with enforced wallet value.
            // If there is one, we ignore it.
            excess[idx.0] = Some(enforced_wallet_value.clone().sub_with(&wallet_value).rectify());
        }

        finalized_excess_statements[idx.0] = true;

        let current_excess = excess[idx.0].clone().unwrap_or_default();

        let invocation = match &self.program.get_statement(idx).unwrap() {
            Statement::Invocation(invocation) => invocation,
            Statement::Return(_) => {
                // Excess cannot be handled, simply drop it.
                return Ok(());
            }
        };

        let libfunc_cost = &self.branch_costs[idx.0];

        let wallet_at_fn = &|statement_idx: StatementIdx| self.wallet_at(statement_idx);
        let branch_requirements = get_branch_requirements(
            specific_cost_context,
            wallet_at_fn,
            idx,
            invocation,
            libfunc_cost,
            false,
        );

        // Pass the excess to the branches.
        for (branch_info, branch_cost, branch_requirement) in
            zip_eq3(&invocation.branches, libfunc_cost, branch_requirements)
        {
            let branch_statement = idx.next(branch_info.target);
            if finalized_excess_statements[branch_statement.0] {
                // Don't update statements which were already visited.
                return Ok(());
            }

            let future_wallet_value = self.wallet_at(branch_statement).value;
            let mut actual_excess = current_excess.clone();

            if invocation.branches.len() > 1 {
                if let BranchCost::WithdrawGas(WithdrawGasBranchInfo { success: true, .. }) =
                    branch_cost
                {
                    let planned_withdrawal = specific_cost_context.get_gas_withdrawal(
                        idx,
                        branch_cost,
                        &wallet_value,
                        future_wallet_value,
                    )?;

                    // Note that planned_withdrawal may be either positive (where there is an actual
                    // withdrawal) or negative (where we do not need to withdraw and the failing
                    // branch is more expensive than the success branch).
                    actual_excess = actual_excess.sub_with(&planned_withdrawal).rectify();
                } else {
                    // Branch align of a non-withdraw-gas statement.
                    // If there are branch align, increase the excess by the current difference,
                    // so that future statements will be able to use it (e.g., `redeposit_gas`).
                    actual_excess = actual_excess.add_with(
                        &wallet_value.clone().sub_with(&branch_requirement.value).rectify(),
                    );
                }
            } else if let BranchCost::RedepositGas = branch_cost {
                // All the excess can be redeposited.
                actual_excess = Default::default();
            } else if let BranchCost::FunctionCost { sign: BranchCostSign::Add, .. } = branch_cost {
                // The difference between `wallet_value` and `branch_requirement.value` is the
                // amount of "wasted" refund (refund that could not be used in the first
                // iteration) - this amount can be added to the excess.
                actual_excess = actual_excess
                    .add_with(&wallet_value.clone().sub_with(&branch_requirement.value).rectify())
            }

            // Update the excess for `branch_statement` using the minimum of the existing excess and
            // `actual_excess`.
            excess[branch_statement.0] = Some(match excess[branch_statement.0].take() {
                Some(current_value) => current_value.min_with(&actual_excess),
                None => actual_excess,
            });
        }
        Ok(())
    }
}

/// Generates a topological ordering of the statements according to the given dependencies_callback.
///
/// Each statement appears in the ordering after its dependencies.
fn compute_reverse_topological_order<
    Dependencies: IntoIterator<Item = StatementIdx>,
    DependenciesCallback: Fn(StatementIdx) -> Dependencies,
>(
    n_statements: usize,
    detect_cycles: bool,
    dependencies_callback: DependenciesCallback,
) -> Result<Vec<StatementIdx>, CostError> {
    reverse_topological_ordering(
        detect_cycles,
        (0..n_statements).map(StatementIdx),
        n_statements,
        |idx| Ok(dependencies_callback(idx)),
        |_| CostError::UnexpectedCycle,
    )
}

pub struct PreCostContext {}

impl SpecificCostContextTrait<PreCost> for PreCostContext {
    fn to_cost_map(cost: PreCost) -> CostTokenMap<i64> {
        cost.0.into_iter().map(|(token_type, val)| (token_type, val.into())).collect()
    }

    fn into_full_cost_iter(cost: PreCost) -> impl Iterator<Item = (CostTokenType, i64)> {
        CostTokenType::iter_precost().map(move |token_type| {
            (*token_type, cost.0.get(token_type).copied().unwrap_or_default().into())
        })
    }

    fn get_gas_withdrawal(
        &self,
        _idx: StatementIdx,
        _branch_cost: &BranchCost,
        wallet_value: &PreCost,
        future_wallet_value: PreCost,
    ) -> Result<PreCost, CostError> {
        Ok(PreCost::sub_with(future_wallet_value, wallet_value))
    }

    fn get_branch_requirement(
        &self,
        wallet_at_fn: &impl Fn(StatementIdx) -> WalletInfo<PreCost>,
        idx: StatementIdx,
        branch_info: &BranchInfo,
        branch_cost: &BranchCost,
    ) -> WalletInfo<PreCost> {
        let branch_cost = match branch_cost {
            BranchCost::Regular { const_cost: _, pre_cost } => pre_cost.clone(),
            BranchCost::BranchAlign | BranchCost::RedepositGas | BranchCost::GetUnspentGas => {
                Default::default()
            }
            BranchCost::FunctionCost { const_cost: _, function, sign } => {
                let func_cost = wallet_at_fn(function.entry_point).value;
                match sign {
                    BranchCostSign::Add => -func_cost,
                    BranchCostSign::Subtract => func_cost,
                }
            }
            BranchCost::WithdrawGas(info) => {
                if info.success {
                    // If withdraw_gas succeeds, we don't need to take
                    // future_wallet_value into account, so we simply return.
                    return Default::default();
                } else {
                    Default::default()
                }
            }
        };
        let future_wallet_value = wallet_at_fn(idx.next(branch_info.target)).value;
        WalletInfo::from(PreCost::add_with(branch_cost, &future_wallet_value))
    }
}

/// Extension of [CostTypeTrait] that can be used in post-cost computation [PostcostContext].
pub trait PostCostTypeEx: CostTypeTrait + Copy + Add<Output = Self> + Sub<Output = Self> {
    /// Constructor from [ConstCost].
    fn from_const_cost(const_cost: &ConstCost) -> Self;

    /// See [SpecificCostContextTrait::into_full_cost_iter].
    fn into_full_cost_iter(self) -> impl Iterator<Item = (CostTokenType, i64)>;
}

impl PostCostTypeEx for i32 {
    fn from_const_cost(const_cost: &ConstCost) -> Self {
        const_cost.cost()
    }

    fn into_full_cost_iter(self) -> impl Iterator<Item = (CostTokenType, i64)> {
        [(CostTokenType::Const, self.into())].into_iter()
    }
}

impl PostCostTypeEx for ConstCost {
    fn from_const_cost(const_cost: &ConstCost) -> Self {
        *const_cost
    }

    fn into_full_cost_iter(self) -> impl Iterator<Item = (CostTokenType, i64)> {
        [
            (CostTokenType::Step, self.steps.into()),
            (CostTokenType::Hole, self.holes.into()),
            (CostTokenType::RangeCheck, self.range_checks.into()),
            (CostTokenType::RangeCheck96, self.range_checks96.into()),
        ]
        .into_iter()
    }
}

pub struct PostcostContext<'a, GetApChangeFn: Fn(StatementIdx) -> usize> {
    pub get_ap_change_fn: &'a GetApChangeFn,
    pub precost_gas_info: &'a GasInfo,
}

impl<CostType: PostCostTypeEx, GetApChangeFn: Fn(StatementIdx) -> usize>
    SpecificCostContextTrait<CostType> for PostcostContext<'_, GetApChangeFn>
{
    fn to_cost_map(cost: CostType) -> CostTokenMap<i64> {
        if cost == CostType::default() {
            Default::default()
        } else {
            Self::into_full_cost_iter(cost).collect()
        }
    }

    fn into_full_cost_iter(cost: CostType) -> impl Iterator<Item = (CostTokenType, i64)> {
        cost.into_full_cost_iter()
    }

    fn get_gas_withdrawal(
        &self,
        idx: StatementIdx,
        branch_cost: &BranchCost,
        wallet_value: &CostType,
        future_wallet_value: CostType,
    ) -> Result<CostType, CostError> {
        let BranchCost::WithdrawGas(info) = branch_cost else {
            panic!("Unexpected BranchCost: {branch_cost:?}.");
        };
        assert!(info.success, "Unexpected BranchCost: Expected `success == true`, got {info:?}.");

        let withdraw_gas_cost =
            CostType::from_const_cost(&self.compute_withdraw_gas_cost(idx, info));
        Ok(future_wallet_value + withdraw_gas_cost - *wallet_value)
    }

    fn get_branch_requirement(
        &self,
        wallet_at_fn: &impl Fn(StatementIdx) -> WalletInfo<CostType>,
        idx: StatementIdx,
        branch_info: &BranchInfo,
        branch_cost: &BranchCost,
    ) -> WalletInfo<CostType> {
        let branch_cost_val = match branch_cost {
            BranchCost::Regular { const_cost, pre_cost: _ } => {
                CostType::from_const_cost(const_cost)
            }
            BranchCost::BranchAlign => {
                let ap_change = (self.get_ap_change_fn)(idx);
                let res = if ap_change == 0 {
                    ConstCost::default()
                } else {
                    ConstCost {
                        steps: 1,
                        holes: ap_change.into_or_panic(),
                        range_checks: 0,
                        range_checks96: 0,
                    }
                };
                CostType::from_const_cost(&res)
            }
            BranchCost::FunctionCost { const_cost, function, sign } => {
                let cost = wallet_at_fn(function.entry_point).value
                    + CostType::from_const_cost(const_cost);
                match sign {
                    BranchCostSign::Add => CostType::default() - cost,
                    BranchCostSign::Subtract => cost,
                }
            }
            BranchCost::WithdrawGas(info) => {
                let cost = CostType::from_const_cost(&self.compute_withdraw_gas_cost(idx, info));

                // If withdraw_gas succeeds, we don't need to take
                // future_wallet_value into account, so we simply return.
                if info.success {
                    return WalletInfo::from(cost);
                }
                cost
            }
            BranchCost::RedepositGas | BranchCost::GetUnspentGas => {
                CostType::from_const_cost(&self.compute_redeposit_gas_cost(idx))
            }
        };
        let future_wallet_value = wallet_at_fn(idx.next(branch_info.target)).value;
        WalletInfo { value: branch_cost_val + future_wallet_value }
    }
}

impl<'a, GetApChangeFn: Fn(StatementIdx) -> usize> PostcostContext<'a, GetApChangeFn> {
    /// Computes the cost of the withdraw_gas libfunc.
    fn compute_withdraw_gas_cost(
        &self,
        idx: StatementIdx,
        info: &WithdrawGasBranchInfo,
    ) -> ConstCost {
        info.const_cost(|token_type| {
            self.precost_gas_info.variable_values[&(idx, token_type)].into_or_panic()
        })
    }

    /// Computes the cost of the redeposit_gas libfunc.
    fn compute_redeposit_gas_cost(&self, idx: StatementIdx) -> ConstCost {
        ConstCost::steps(
            BuiltinCostsType::cost_computation_steps(false, |token_type| {
                self.precost_gas_info.variable_values[&(idx, token_type)].into_or_panic()
            })
            .into_or_panic(),
        )
    }
}
