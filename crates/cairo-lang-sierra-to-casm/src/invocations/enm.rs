use std::iter;

use cairo_lang_casm::ap_change::ApplyApChange;
use cairo_lang_casm::builder::CasmBuilder;
use cairo_lang_casm::cell_expression::CellExpression;
use cairo_lang_casm::instructions::{AssertEqInstruction, Instruction, InstructionBody};
use cairo_lang_casm::operand::{CellRef, ResOperand};
use cairo_lang_casm::{casm, casm_build_extend, casm_extend, cell_ref};
use cairo_lang_sierra::extensions::ConcreteLibfunc;
use cairo_lang_sierra::extensions::enm::{
    EnumBoxedMatchConcreteLibfunc, EnumConcreteLibfunc, EnumInitConcreteLibfunc,
    EnumMatchV2ConcreteLibfunc,
};
use cairo_lang_sierra::ids::ConcreteTypeId;
use cairo_lang_sierra::program::{BranchInfo, BranchTarget};
use cairo_lang_utils::casts::IntoOrPanic;
use cairo_lang_utils::{require, try_extract_matches};
use itertools::{Itertools, chain, repeat_n};
use num_bigint::BigInt;
use starknet_types_core::felt::{Felt as Felt252, NonZeroFelt};

use super::{
    CompiledInvocation, CompiledInvocationBuilder, InvocationError, ReferenceExpressionView,
};
use crate::invocations::{CostValidationInfo, ProgramInfo, add_input_variables, misc};
use crate::references::{ReferenceExpression, ReferencesError};
use crate::relocations::{Relocation, RelocationEntry};

/// Builds instructions for Sierra enum operations.
pub fn build(
    libfunc: &EnumConcreteLibfunc,
    builder: CompiledInvocationBuilder<'_>,
) -> Result<CompiledInvocation, InvocationError> {
    match libfunc {
        EnumConcreteLibfunc::Init(EnumInitConcreteLibfunc { index, n_variants, .. }) => {
            build_enum_init(builder, *index, *n_variants)
        }
        EnumConcreteLibfunc::FromBoundedInt(libfunc) => {
            build_enum_from_bounded_int(builder, libfunc.n_variants)
        }
        EnumConcreteLibfunc::Match(_) | EnumConcreteLibfunc::SnapshotMatch(_) => {
            build_enum_match(builder)
        }
        EnumConcreteLibfunc::BoxedMatch(libfunc) => build_enum_boxed_match(libfunc, builder),
        EnumConcreteLibfunc::MatchV2(libfunc) => build_enum_match_v2(libfunc, builder),
    }
}

/// Handles statement for initializing an enum.
/// For example, with this setup
/// ```ignore
/// type felt252_ty = felt252;
/// type unit_ty = Tuple;
/// type Option = Enum<felt252_ty, unit_ty>;
/// libfunc init_option_some = enum_init<Option, 0>;
/// felt252_const<8>() -> (felt8);
/// ```
/// this "Sierra statement"
/// ```ignore
/// init_option_some(felt8=[ap-5]) -> (some_id);
/// ```
/// translates to these CASM instructions:
/// ```ignore
/// [ap] = 0; ap++
/// [ap] = 8; ap++
/// ```
fn build_enum_init(
    builder: CompiledInvocationBuilder<'_>,
    index: usize,
    n_variants: usize,
) -> Result<CompiledInvocation, InvocationError> {
    let [expression] = builder.try_get_refs()?;
    let init_arg_cells = &expression.cells;
    let variant_selector = get_variant_selector(n_variants, index)?;

    let variant_size = builder
        .program_info
        .type_sizes
        .get(&builder.libfunc.param_signatures()[0].ty)
        .ok_or(InvocationError::UnknownTypeData)?
        .to_owned();
    if init_arg_cells.len() != variant_size.into_or_panic::<usize>() {
        return Err(InvocationError::InvalidReferenceExpressionForArgument);
    }
    // Pad the variant to match the size of the largest variant.
    let Ok(Ok(concrete_enum_type)) =
        builder.libfunc.output_types().exactly_one().map(|branch| branch.exactly_one())
    else {
        unreachable!("EnumInit has only a single branch with a single output type");
    };
    let enum_size = get_enum_size(&builder.program_info, concrete_enum_type)
        .ok_or(InvocationError::UnknownTypeData)?;
    let num_padding = enum_size - 1 - variant_size;
    let inner_value = chain!(
        repeat_n(CellExpression::Immediate(BigInt::from(0)), num_padding.into_or_panic()),
        init_arg_cells.iter().cloned(),
    )
    .collect();

    let enum_val = EnumView {
        variant_selector: CellExpression::Immediate(BigInt::from(variant_selector)),
        inner_value,
    };
    let output_expressions = [enum_val.to_reference_expression()].into_iter();
    Ok(builder.build_only_reference_changes(output_expressions))
}

/// Returns the variant selector for variant `index` out of `n_variants`.
pub fn get_variant_selector(n_variants: usize, index: usize) -> Result<usize, InvocationError> {
    Ok(if n_variants <= 2 {
        // For num_branches <= 2, we use the index as the variant_selector as the `match`
        // implementation jumps to the index 0 statement on 0, and to the index 1 statement on
        // 1.
        index
    } else {
        // For num_branches > 2, the `enum_match` libfunc is implemented using a jump table. In
        // order to optimize `enum_match`, we define the variant_selector as the relevant
        // relative jump in case we match the actual variant.
        //
        // - To jump to the variant in index 0, we skip the jump table and directly jump to it. Its
        //   location is (2 * n - 1) CASM steps ahead, where n is the number of variants in this
        //   enum (2 per variant but the first variant, and 1 for the first jump with a deref
        //   operand).
        // - To jump to the variant in index k, we add "jump rel (2 * (n - k) - 1)" as the first
        //   jump is of size 1 and the rest of the jump instructions are with an immediate operand,
        //   which makes them of size 2.
        (n_variants - index).checked_mul(2).ok_or(InvocationError::IntegerOverflow)? - 1
    })
}

fn build_enum_from_bounded_int(
    builder: CompiledInvocationBuilder<'_>,
    n_variants: usize,
) -> Result<CompiledInvocation, InvocationError> {
    if n_variants <= 2 {
        return misc::build_identity(builder);
    }

    let [value] = builder.try_get_single_cells()?;
    let mut casm_builder = CasmBuilder::with_capacity(1, 0);
    add_input_variables! {casm_builder,
        deref value;
    };

    // Given the number of variants, `n`, and the index of the variant `0 <= k < n`:
    // The variant selector for enums with 3 or more variants is the relative jump to the variant
    // handle which is `2 * (n - k) - 1`.
    // `2 * (n - k) - 1 = 2*n - 2*k - 1 = 2 * (2*n - 1) / 2 - 2*k = 2 * ((2*n - 1) / 2 - k)`
    // Define `(2*n - 1) / 2` as `m` - which is known in compilation time.
    // Hence the variant selector is `2 * (m - k)` or alternatively `-2 * (k - m)`

    let m = (Felt252::from(n_variants * 2 - 1).field_div(&NonZeroFelt::TWO)).to_bigint();
    casm_build_extend! {casm_builder,
        const m = m;
        const negative_two = -2;
        tempvar value_minus_m = value - m;
        let variant_selector = value_minus_m * negative_two;
    };

    Ok(builder.build_from_casm_builder(
        casm_builder,
        [("Fallthrough", &[&[variant_selector]], None)],
        CostValidationInfo::default(),
    ))
}

/// Handles statement for matching an enum.
fn build_enum_match(
    builder: CompiledInvocationBuilder<'_>,
) -> Result<CompiledInvocation, InvocationError> {
    let concrete_enum_type = &builder.libfunc.param_signatures()[0].ty;
    let [expression] = builder.try_get_refs()?;
    let matched_var = EnumView::try_get_view(expression, &builder.program_info, concrete_enum_type)
        .map_err(|_| InvocationError::InvalidReferenceExpressionForArgument)?;
    // Verify variant_selector is of type deref. This is the case with an enum_value
    // that was validly created and then stored.
    let variant_selector =
        try_extract_matches!(matched_var.variant_selector, CellExpression::Deref)
            .ok_or(InvocationError::InvalidReferenceExpressionForArgument)?;

    let mut branch_output_sizes: Vec<usize> = Vec::new();
    for branch_outputs in builder.libfunc.output_types() {
        let Ok(branch_output) = branch_outputs.exactly_one() else {
            unreachable!("EnumMatch branches only have a single output.");
        };
        let branch_output_size = builder
            .program_info
            .type_sizes
            .get(branch_output)
            .ok_or(InvocationError::UnknownTypeData)?;
        branch_output_sizes.push((*branch_output_size).into_or_panic());
    }
    let output_expressions = branch_output_sizes.into_iter().map(|size| {
        // The size of an output must be smaller than the size of `matched_var.inner_value` as the
        // size of inner_value is fixed and is calculated as the max of the sizes of all the
        // variants (which are the outputs in all the branches). Thus it is guaranteed that the
        // iter we generate here is of size `size` (and not less).
        let padding_size = matched_var.inner_value.len() - size;
        vec![ReferenceExpression {
            cells: matched_var.inner_value.iter().skip(padding_size).cloned().collect(),
        }]
        .into_iter()
    });

    let num_branches = builder.invocation.branches.len();
    if num_branches <= 2 {
        build_enum_match_short(builder, variant_selector, output_expressions)
    } else {
        build_enum_match_long(builder, variant_selector, output_expressions)
    }
}

/// Handles statement for matching an enum with 1 or 2 variants.
/// For example, with this setup
/// ```ignore
/// type felt252_ty = felt252;
/// type unit_ty = Tuple;
/// type Option = Enum<felt252_ty, unit_ty>;
/// libfunc init_option_some = enum_init<Option, 0>;
/// libfunc match_option = enum_match<Option>;
/// felt252_const<8>() -> (felt8);
/// init_option_some(felt8=[ap-5]) -> (enum_var);
/// ````
/// this "Sierra statement" (2-variants-enum)
/// ```ignore
/// match_option(enum_var=[ap-10]) {fallthrough(some=[ap-9]), 2000(none=[ap-9])};
/// ```
/// translates to these CASM instructions:
/// ```ignore
/// jmp rel <jump_offset_2000> if [ap-10] != 0
/// jmp rel <jump_offset_fallthrough>
/// ```
/// Or this "Sierra statement" (single-variant-enum)
/// ```ignore
/// match_option(enum_var=[ap-10]) {fallthrough(var=[ap-9])};
/// ```
/// translates to 0 CASM instructions.
///
/// Assumes that builder.invocation.branches.len() == output_expressions.len() and that
/// builder.invocation.branches.len() <= 2.
fn build_enum_match_short(
    builder: CompiledInvocationBuilder<'_>,
    variant_selector: CellRef,
    output_expressions: impl ExactSizeIterator<
        Item = impl ExactSizeIterator<Item = ReferenceExpression>,
    >,
) -> Result<CompiledInvocation, InvocationError> {
    build_enum_match_short_ex(builder, variant_selector, output_expressions, Vec::with_capacity(1))
}

/// Extended version of `build_enum_match_short` that allows prepending instructions.
fn build_enum_match_short_ex(
    builder: CompiledInvocationBuilder<'_>,
    variant_selector: CellRef,
    output_expressions: impl ExactSizeIterator<
        Item = impl ExactSizeIterator<Item = ReferenceExpression>,
    >,
    mut instructions: Vec<Instruction>,
) -> Result<CompiledInvocation, InvocationError> {
    let mut relocations = Vec::new();
    let base_instruction_count = instructions.len();

    // First branch is fallthrough. If there is only one branch, this `match` statement is
    // translated to nothing in Casm.

    // If we have 2 branches, add the jump_nz instruction to branch 1 if variant_selector != 0.
    if let Some(branch) = builder.invocation.branches.get(1) {
        let statement_id = match branch {
            BranchInfo { target: BranchTarget::Statement(statement_id), .. } => *statement_id,
            _ => panic!("malformed invocation"),
        };

        instructions.extend(casm! { jmp rel 0 if variant_selector != 0; }.instructions);
        relocations.push(RelocationEntry {
            instruction_idx: base_instruction_count,
            relocation: Relocation::RelativeStatementId(statement_id),
        });
    }

    Ok(builder.build(instructions, relocations, output_expressions))
}

/// Handles statement for matching an enum with 3+ variants.
/// For example, with this setup
/// ```ignore
/// type felt252_ty = felt252;
/// type Positivity = Enum<felt252_ty, felt252_ty, felt252_ty>;
/// libfunc init_positive = enum_init<Positivity, 0>;
/// libfunc match_positivity = enum_match<Positivity>;
/// felt252_const<8>() -> (felt8);
/// init_positive(felt8=[ap-5]) -> (enum_var);
/// ````
/// this "Sierra statement" (3-variants-enum)
/// ```ignore
/// match_positivity(enum_var=[ap-10]) {fallthrough(pos=[ap-9]), 2000(neg=[ap-9]), 3000(zero=[ap-9])};
/// ```
/// translates to these CASM instructions:
/// ```ignore
/// jmp rel [ap-10]
/// jmp rel <jump_offset_2000>
/// jmp rel <jump_offset_3000>
/// ```
/// Where in the first location of the enum_var there will be the jmp_table_idx (2*n-1 for
/// branch index 0 (where n is the number of variants of this enum), 2*n-3 for branch index 1, 2*n-5
/// for branch index n-2 and so on: (2 * (n - k) - 1) for branch index k).
///
/// Assumes that builder.invocation.branches.len() == output_expressions.len() > 2.
fn build_enum_match_long(
    builder: CompiledInvocationBuilder<'_>,
    variant_selector: CellRef,
    output_expressions: impl ExactSizeIterator<
        Item = impl ExactSizeIterator<Item = ReferenceExpression>,
    >,
) -> Result<CompiledInvocation, InvocationError> {
    let expected_instruction_count = builder.invocation.branches.len() + 1;
    build_enum_match_long_ex(
        builder,
        variant_selector,
        output_expressions,
        Vec::with_capacity(expected_instruction_count),
    )
}

/// Extended version of `build_enum_match_long` that allows prepending instructions.
fn build_enum_match_long_ex(
    builder: CompiledInvocationBuilder<'_>,
    variant_selector: CellRef,
    output_expressions: impl ExactSizeIterator<
        Item = impl ExactSizeIterator<Item = ReferenceExpression>,
    >,
    mut instructions: Vec<Instruction>,
) -> Result<CompiledInvocation, InvocationError> {
    let target_statement_ids = builder.invocation.branches[1..].iter().map(|b| match b {
        BranchInfo { target: BranchTarget::Statement(stmnt_id), .. } => *stmnt_id,
        _ => panic!("malformed invocation"),
    });

    let base_instruction_count = instructions.len();

    // The first instruction is the jmp to the relevant index in the jmp table.
    let mut ctx = casm! { jmp rel variant_selector; };
    let mut relocations = Vec::new();

    // Add a jump-table entry for all the branches but the first one (we directly jump to it from
    // the first jump above).
    for (i, stmnt_id) in target_statement_ids.rev().enumerate() {
        // Add the jump instruction to the relevant target.
        casm_extend!(ctx, jmp rel 0;);
        relocations.push(RelocationEntry {
            instruction_idx: base_instruction_count + i + 1,
            relocation: Relocation::RelativeStatementId(stmnt_id),
        });
    }

    instructions.extend(ctx.instructions);
    Ok(builder.build(instructions, relocations, output_expressions))
}

/// A struct representing an actual enum value in the Sierra program.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct EnumView {
    /// The selector of the active variant.
    /// It is `CellExpression::Immediate` right after `enum_init`, and `CellExpression::Deref`
    /// after the enum value is stored in memory.
    pub variant_selector: CellExpression,
    /// The inner value of the enum (a flat vector of cell expressions), padded with
    /// zero `CellExpression::Immediate` cells to match the size of the largest variant.
    pub inner_value: Vec<CellExpression>,
}

impl ReferenceExpressionView for EnumView {
    type Error = ReferencesError;

    fn try_get_view(
        expr: &ReferenceExpression,
        program_info: &ProgramInfo<'_>,
        enum_concrete_type: &ConcreteTypeId,
    ) -> Result<Self, Self::Error> {
        let enum_size = get_enum_size(program_info, enum_concrete_type)
            .ok_or(ReferencesError::InvalidReferenceTypeForArgument)?
            .into_or_panic::<usize>();
        // Verify the size.
        if expr.cells.len() != enum_size {
            return Err(ReferencesError::InvalidReferenceTypeForArgument);
        }

        let mut expr_cells_iter = expr.cells.iter();
        let variant_selector =
            expr_cells_iter.next().ok_or(ReferencesError::InvalidReferenceTypeForArgument)?.clone();

        Ok(EnumView { variant_selector, inner_value: expr_cells_iter.cloned().collect() })
    }

    fn to_reference_expression(self) -> ReferenceExpression {
        ReferenceExpression {
            cells: chain!(
                // Variant selector
                vec![self.variant_selector].into_iter(),
                // actual value's cells
                self.inner_value.into_iter(),
            )
            .collect(),
        }
    }
}

/// Gets the size of the given concrete enum type.
fn get_enum_size(
    program_info: &ProgramInfo<'_>,
    concrete_enum_type: &ConcreteTypeId,
) -> Option<i16> {
    Some(*program_info.type_sizes.get(concrete_enum_type)?)
}

/// Generates CASM instructions for matching a boxed enum into individual boxed variants.
///
/// This function takes a boxed enum (stored in a single memory cell containing the address)
/// and branches based on the variant selector, returning a box pointing to the appropriate variant.
fn build_enum_boxed_match(
    libfunc: &EnumBoxedMatchConcreteLibfunc,
    builder: CompiledInvocationBuilder<'_>,
) -> Result<CompiledInvocation, InvocationError> {
    let num_branches = builder.invocation.branches.len();

    // Handle zero variants case - no instructions needed for uninhabited type.
    if num_branches == 0 {
        return Ok(builder.build(
            vec![],
            vec![],
            iter::empty::<iter::Empty<ReferenceExpression>>(),
        ));
    }

    let [input_ptr] = builder.try_get_single_cells()?;
    let (mut boxed_enum_ptr, orig_offset) = input_ptr
        .to_deref_with_offset()
        .ok_or(InvocationError::InvalidReferenceExpressionForArgument)?;

    let orig_offset: i16 = orig_offset
        .try_into()
        .ok()
        .ok_or(InvocationError::InvalidReferenceExpressionForArgument)?;

    // For single variant enums, no branching is needed - just return the variant box.
    if num_branches == 1 {
        // The box should point to: base_addr + 1 (selector).
        let variant_box = CellExpression::add_with_const(boxed_enum_ptr, orig_offset + 1);
        let output_expressions_for_branch =
            [ReferenceExpression::from_cell(variant_box)].into_iter();
        return Ok(builder.build(vec![], vec![], [output_expressions_for_branch].into_iter()));
    }

    // Calculate the size of each variant.
    let variant_sizes: Vec<i16> = libfunc
        .variants
        .iter()
        .map(|variant_ty| builder.program_info.type_sizes.get(variant_ty).copied())
        .collect::<Option<_>>()
        .ok_or(InvocationError::InvalidReferenceExpressionForArgument)?;

    // The enum size is 1 (selector) + max(variant_sizes).
    let max_variant_size = *variant_sizes.iter().max().unwrap();

    // Load the variant selector into a temporary - this is a double deref.
    let instructions = vec![Instruction {
        body: InstructionBody::AssertEq(AssertEqInstruction {
            a: cell_ref!([ap]),
            b: ResOperand::DoubleDeref(boxed_enum_ptr, orig_offset),
        }),
        inc_ap: true,
        hints: vec![],
    }];

    // Fix boxed_enum_ptr to account for the `inc_ap` above.
    assert!(boxed_enum_ptr.apply_known_ap_change(1));

    // For each branch, we need to create a reference to Box<Variant>.
    // The variant data starts at offset 1 + padding to skip to the variant.
    let output_expressions_for_branches = variant_sizes.iter().map(|&variant_size| {
        // Calculate padding: the variant is right-aligned in the enum's value space.
        let padding = max_variant_size - variant_size;
        // The box should point to: base_addr + 1 (selector) + padding.
        let variant_box = CellExpression::add_with_const(boxed_enum_ptr, orig_offset + 1 + padding);

        vec![ReferenceExpression::from_cell(variant_box)].into_iter()
    });

    let variant_selector_cell = cell_ref!([ap - 1]);

    if num_branches == 2 {
        build_enum_match_short_ex(
            builder,
            variant_selector_cell,
            output_expressions_for_branches,
            instructions,
        )
    } else {
        build_enum_match_long_ex(
            builder,
            variant_selector_cell,
            output_expressions_for_branches,
            instructions,
        )
    }
}

/// Handles statement for matching an enum, a snapshot of an enum, or a box of either.
///
/// The variant is found by a binary search over booleans provided by hints, and the leaf of each
/// variant asserts the indicator has the value of that variant.
///
/// For example, this "Sierra statement" (3-variants-enum, with indicators 5, 3 and 1)
/// ```ignore
/// enum_match_v2<Positivity>(enum_var=[ap-10]) {fallthrough(pos), 2000(neg), 3000(zero)};
/// ```
/// translates to these CASM instructions:
/// ```ignore
/// %{ memory[ap + 0] = 5 <= memory[ap + -10] %}
/// jmp rel 12 if [ap + 0] != 0, ap++;
/// %{ memory[ap + 0] = 3 <= memory[ap + -11] %}
/// jmp rel 6 if [ap + 0] != 0, ap++;
/// [ap + -12] = 1;
/// jmp rel <jump_offset_3000>;
/// [ap + -12] = 3;
/// jmp rel <jump_offset_2000>;
/// [ap + -11] = 5;
/// ```
/// An enum with 2 variants requires no search:
/// ```ignore
/// jmp rel <jump_offset_2000> if [ap + -10] != 0;
/// ```
fn build_enum_match_v2(
    libfunc: &EnumMatchV2ConcreteLibfunc,
    builder: CompiledInvocationBuilder<'_>,
) -> Result<CompiledInvocation, InvocationError> {
    let n_variants = libfunc.variants.len();
    let variant_sizes: Vec<i16> = libfunc
        .variants
        .iter()
        .map(|variant_ty| builder.program_info.type_sizes.get(variant_ty).copied())
        .collect::<Option<_>>()
        .ok_or(InvocationError::UnknownTypeData)?;
    let max_variant_size = variant_sizes.iter().max().copied().unwrap_or_default();
    // The variants are right-aligned after the indicator.
    let paddings = variant_sizes.iter().map(|size| max_variant_size - size);

    let mut ctx = casm! {};
    let (indicator, mut branch_outputs) = if libfunc.boxed {
        let [enum_ptr] = builder.try_get_single_cells()?;
        let (mut base_ptr, offset) = enum_ptr
            .to_deref_with_offset()
            .ok_or(InvocationError::InvalidReferenceExpressionForArgument)?;
        // The indicator is only read when it is needed for choosing a branch.
        if n_variants >= 2 {
            let offset = i16::try_from(offset)
                .map_err(|_| InvocationError::InvalidReferenceExpressionForArgument)?;
            casm_extend! {ctx, [ap] = [[&base_ptr] + offset], ap++; };
            require(base_ptr.apply_known_ap_change(1))
                .ok_or(InvocationError::InvalidReferenceExpressionForArgument)?;
        }
        let variant_ptrs = paddings.map(|padding| {
            let variant_offset = i64::from(offset) + 1 + i64::from(padding);
            vec![CellExpression::add_with_const(base_ptr, variant_offset)]
        });
        (cell_ref!([ap - 1]), variant_ptrs.collect_vec())
    } else {
        let [expression] = builder.try_get_refs()?;
        let enum_ty = &builder.libfunc.param_signatures()[0].ty;
        let EnumView { variant_selector, inner_value } =
            EnumView::try_get_view(expression, &builder.program_info, enum_ty)
                .map_err(|_| InvocationError::InvalidReferenceExpressionForArgument)?;
        let indicator = try_extract_matches!(variant_selector, CellExpression::Deref)
            .ok_or(InvocationError::InvalidReferenceExpressionForArgument)?;
        (
            indicator,
            paddings.map(|padding| inner_value[padding.into_or_panic()..].to_vec()).collect(),
        )
    };

    let branches = &builder.invocation.branches;
    let mut relocations = vec![];
    // Adds a relocation of the next added instruction to the statement of the branch of a variant.
    let mut add_variant_relocation = |instruction_idx, variant: usize| {
        let BranchTarget::Statement(statement_id) = branches[variant].target else {
            panic!("malformed invocation");
        };
        relocations.push(RelocationEntry {
            instruction_idx,
            relocation: Relocation::RelativeStatementId(statement_id),
        });
    };
    match n_variants {
        // An enum with no variants has no valid value, so the statement must not be passable.
        0 => {
            casm_extend! {ctx, [fp - 1] = [fp - 1] + 1; };
        }
        1 => {}
        // A single conditional jump chooses between the two branches.
        2 => {
            add_variant_relocation(ctx.instructions.len(), 1);
            casm_extend! {ctx, jmp rel 0 if indicator != 0; };
        }
        // Must split the variants the same way as `enum_match_v2_search_depths`.
        _ => {
            let variant_indicator = |variant| get_variant_selector(n_variants, variant);
            // The ranges of variants left to add the code for, with the indicator at that code,
            // and the depth of their subtree.
            let mut stack = vec![(0..n_variants, indicator, 0)];
            while let Some((variants, mut indicator, depth)) = stack.pop() {
                if variants.len() == 1 {
                    let variant = variants.start;
                    // Adjusting for the cells allocated for the hints on the way to the variant.
                    for cell in &mut branch_outputs[variant] {
                        require(cell.apply_known_ap_change(depth))
                            .ok_or(InvocationError::InvalidReferenceExpressionForArgument)?;
                    }
                    let expected_indicator = variant_indicator(variant)?;
                    casm_extend! {ctx, indicator = expected_indicator; };
                    // The first variant is the last one added, and falls through.
                    if variant != 0 {
                        add_variant_relocation(ctx.instructions.len(), variant);
                        casm_extend! {ctx, jmp rel 0; };
                    }
                    continue;
                }
                let mid = variants.start + variants.len() / 2;
                // The indicators decrease with the variant.
                let min_lower_indicator = variant_indicator(mid - 1)?;
                // The jump skips over the code of the subtree of the upper variants, which is
                // added right after it. A subtree of `k` variants has `k` leaves, each an
                // assertion and a jump (of size 4), and `k - 1` splits, each a conditional jump
                // (of size 2). As the jump is relative to its own start, its size (2) is added,
                // for a total of `4k + 2(k - 1) + 2 = 6k`.
                // The first variant, the only one with no jump, is never an upper variant.
                let upper_code_size = 6 * (variants.end - mid);
                casm_extend! {ctx,
                    %{ memory [ap + 0] = min_lower_indicator <= memory indicator %}
                    jmp rel upper_code_size if [ap + 0] != 0, ap++;
                };
                // Adjusting for the cell allocated for the hint.
                require(indicator.apply_known_ap_change(1))
                    .ok_or(InvocationError::InvalidReferenceExpressionForArgument)?;
                // The code of the upper variants is added first, as it is not jumped to.
                stack.push((variants.start..mid, indicator, depth + 1));
                stack.push((mid..variants.end, indicator, depth + 1));
            }
        }
    }
    Ok(builder.build(
        ctx.instructions,
        relocations,
        branch_outputs.into_iter().map(|cells| [ReferenceExpression { cells }].into_iter()),
    ))
}
