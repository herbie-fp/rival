//! Precision tuning logic using amplification bounds

use crate::eval::{
    instructions::InstructionData,
    machine::{Discretization, Hint, Machine},
    tricks::{AmplBounds, TrickContext, clamp_to_bits},
};
use itertools::{enumerate, izip};

/// Compute precision targets for instructions based on amplification bounds
pub(super) fn precision_tuning<D: Discretization>(
    machine: &Machine<D>,
    hints: &[Hint],
    repeats: &[bool],
    vprecs_max: &mut [u32],
    vprecs_min: &mut [u32],
) -> bool {
    let ctx = TrickContext::new(
        machine.iteration,
        machine.lower_bound_early_stopping,
        machine.bumps_activated,
        machine.slack_unit,
    );

    for idx in (0..machine.instructions.len()).rev() {
        if repeats[idx] {
            continue;
        }

        let instruction = &machine.instructions[idx];
        let output = &machine.registers[idx];
        let parent_upper = vprecs_max[idx];
        let parent_lower = vprecs_min[idx];
        let base_precision = machine.initial_precisions[idx];

        vprecs_max[idx] = base_precision
            .saturating_add(parent_upper)
            .clamp(machine.min_precision, machine.max_precision);

        if machine.lower_bound_early_stopping {
            if parent_lower >= machine.max_precision {
                return true;
            }
        } else if vprecs_max[idx] == machine.max_precision {
            return true;
        }

        // An unselected operand may still be active through another output.
        // Only the copied operand inherits this alias's precision requirements.
        if let Hint::Alias(pos) = hints[idx] {
            if let Some(child) = instruction.data.input_at(pos as usize) {
                propagate_child(
                    child,
                    AmplBounds::zero(),
                    parent_upper,
                    parent_lower,
                    vprecs_max,
                    vprecs_min,
                );
            }
            continue;
        }

        // Propagate precision requirements to children based on error amplification.
        match &instruction.data {
            InstructionData::LoadInput { .. }
            | InstructionData::Literal { .. }
            | InstructionData::Rational { .. }
            | InstructionData::Constant { .. } => {}
            InstructionData::Unary { op, arg } => {
                let bounds = ctx.bounds_for_unary(*op, output, &machine.registers[*arg]);
                propagate_child(
                    *arg,
                    bounds,
                    parent_upper,
                    parent_lower,
                    vprecs_max,
                    vprecs_min,
                );
            }
            InstructionData::UnaryParam { op, param, arg } => {
                let bounds =
                    ctx.bounds_for_unary_param(*op, *param, output, &machine.registers[*arg]);
                propagate_child(
                    *arg,
                    bounds,
                    parent_upper,
                    parent_lower,
                    vprecs_max,
                    vprecs_min,
                );
            }
            InstructionData::Binary { op, lhs, rhs } => {
                let (lhs_bounds, rhs_bounds) = ctx.bounds_for_binary(
                    *op,
                    output,
                    &machine.registers[*lhs],
                    &machine.registers[*rhs],
                );
                propagate_child(
                    *lhs,
                    lhs_bounds,
                    parent_upper,
                    parent_lower,
                    vprecs_max,
                    vprecs_min,
                );
                propagate_child(
                    *rhs,
                    rhs_bounds,
                    parent_upper,
                    parent_lower,
                    vprecs_max,
                    vprecs_min,
                );
            }
            InstructionData::Ternary {
                op,
                arg1,
                arg2,
                arg3,
            } => {
                let (bounds1, bounds2, bounds3) = ctx.bounds_for_ternary(
                    *op,
                    output,
                    &machine.registers[*arg1],
                    &machine.registers[*arg2],
                    &machine.registers[*arg3],
                );
                propagate_child(
                    *arg1,
                    bounds1,
                    parent_upper,
                    parent_lower,
                    vprecs_max,
                    vprecs_min,
                );
                propagate_child(
                    *arg2,
                    bounds2,
                    parent_upper,
                    parent_lower,
                    vprecs_max,
                    vprecs_min,
                );
                propagate_child(
                    *arg3,
                    bounds3,
                    parent_upper,
                    parent_lower,
                    vprecs_max,
                    vprecs_min,
                );
            }
        }
    }
    false
}

/// Update a child register with propagated precision requirements
fn propagate_child(
    child_reg: usize,
    bounds: AmplBounds,
    parent_upper: u32,
    parent_lower: u32,
    vprecs_max: &mut [u32],
    vprecs_min: &mut [u32],
) {
    // TODO: We actually don't need clamp_to_bits here-- we can simply cast as u32 because we
    // assume that all stored precisions are positive and a cast won't overflow; see if there's
    // any noticeable performance difference if we don't use clamp_to_bits (likely not significant).
    vprecs_max[child_reg] = clamp_to_bits(
        (vprecs_max[child_reg] as i64).max((parent_upper as i64).saturating_add(bounds.upper)),
    );
    vprecs_min[child_reg] = clamp_to_bits(
        (vprecs_min[child_reg] as i64)
            .max((parent_lower as i64).saturating_add(bounds.lower.max(0))),
    );
}

/// Mark instructions that can skip reevaluation and report whether any work remains
pub(super) fn update_repeats<D: Discretization>(
    machine: &mut Machine<D>,
    hints: &[Hint],
    repeats: &mut [bool],
    vprecs_max: &[u32],
    first_tuning_pass: bool,
) -> bool {
    let mut any_reevaluation = false;

    let old_precisions: &[u32] = if first_tuning_pass {
        &machine.initial_precisions
    } else {
        &machine.precisions
    };

    for (idx, (instr, &new_precision, &constant)) in enumerate(izip!(
        &machine.instructions,
        vprecs_max,
        &machine.initial_repeats
    )) {
        if repeats[idx] {
            continue;
        }

        // The copied value changes exactly when its source is reevaluated.
        if let Hint::Alias(pos) = hints[idx] {
            if let Some(child) = instr.data.input_at(pos as usize) {
                repeats[idx] = repeats[child];
            }
            continue;
        }

        let old_precision = old_precisions[idx];
        let reference = if constant {
            machine.best_known_precisions[idx]
        } else {
            old_precision
        };

        // Recompute if precision increases or if any child recomputes.
        let mut children_repeat = true;
        instr.data.for_each_input(|reg| {
            if !repeats[reg] {
                children_repeat = false;
            }
        });

        let precision_has_not_increased = new_precision <= reference && children_repeat;
        let precision_has_increased = !precision_has_not_increased;
        any_reevaluation |= precision_has_increased;

        if constant && precision_has_increased {
            machine.best_known_precisions[idx] = new_precision;
        }

        repeats[idx] = precision_has_not_increased;
    }

    any_reevaluation
}
