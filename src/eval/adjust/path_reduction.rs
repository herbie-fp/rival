//! Path reduction optimization logic for certain operations

use crate::{
    eval::{
        instructions::InstructionData,
        machine::{Discretization, Hint, Machine, PathOutcome},
        ops,
    },
    interval::{ErrorFlags, Ival},
};

/// Mark the child registers an instruction depends on
#[inline]
fn mark_inputs<F: FnMut(usize)>(mark: &mut F, regs: impl IntoIterator<Item = usize>) {
    for r in regs {
        mark(r);
    }
}

/// Apply path reduction for a machine instruction and schedule dependencies
pub(super) fn path_reduction<D: Discretization, F>(
    machine: &Machine<D>,
    idx: usize,
    mark: F,
) -> PathOutcome
where
    F: FnMut(usize),
{
    match &machine.instructions[idx].data {
        InstructionData::Unary { op, .. } => ops::path_reduce_unary(*op, machine, idx, mark),
        InstructionData::UnaryParam { op, .. } => {
            ops::path_reduce_unary_param(*op, machine, idx, mark)
        }
        InstructionData::Binary { op, .. } => ops::path_reduce_binary(*op, machine, idx, mark),
        InstructionData::Ternary { op, .. } => ops::path_reduce_ternary(*op, machine, idx, mark),
        InstructionData::LoadInput { .. }
        | InstructionData::Literal { .. }
        | InstructionData::Rational { .. }
        | InstructionData::Constant { .. } => PathOutcome::execute(true),
    }
}

/// Schedule the instruction that feeds the provided register for execution
pub(super) fn schedule_child(hints: &mut [Hint], reg: usize) {
    if !matches!(hints[reg], Hint::KnownBool(_) | Hint::Alias(_)) {
        hints[reg] = Hint::Execute;
    }
}

/// Handle boolean operations by returning known results or marking inputs
pub fn bool_op_path_reduce<D: Discretization, F>(
    machine: &Machine<D>,
    idx: usize,
    mut mark: F,
) -> PathOutcome
where
    F: FnMut(usize),
{
    let out_reg = idx;
    if let Some(value) = machine.registers[out_reg].known_bool() {
        return PathOutcome::known_bool(value);
    }

    match &machine.instructions[idx].data {
        InstructionData::Binary { lhs, rhs, .. } => {
            mark_inputs(&mut mark, [*lhs, *rhs]);
            PathOutcome::execute(false)
        }
        _ => PathOutcome::execute(false),
    }
}

/// Handle not operations by reusing known outputs or marking the child
pub fn not_op_path_reduce<D: Discretization, F>(
    machine: &Machine<D>,
    idx: usize,
    mut mark: F,
) -> PathOutcome
where
    F: FnMut(usize),
{
    let out_reg = idx;
    if let Some(value) = machine.registers[out_reg].known_bool() {
        return PathOutcome::known_bool(value);
    }

    match &machine.instructions[idx].data {
        InstructionData::Unary { arg, .. } => {
            mark_inputs(&mut mark, [*arg]);
            PathOutcome::execute(false)
        }
        _ => PathOutcome::execute(true),
    }
}

/// Handle assert operations by aliasing known inputs or scheduling reevaluation
pub fn assert_op_path_reduce<D: Discretization, F>(
    machine: &Machine<D>,
    idx: usize,
    mut mark: F,
) -> PathOutcome
where
    F: FnMut(usize),
{
    let instr = &machine.instructions[idx].data;

    if let InstructionData::Unary { arg, .. } = instr {
        if let Some(value) = machine.registers[*arg].known_bool() {
            return PathOutcome::known_bool(value);
        }
        mark_inputs(&mut mark, [*arg]);
        return PathOutcome::execute(false);
    }

    // Non-unary assert: treat as already converged execute.
    PathOutcome::execute(true)
}

/// Handle conditional operations by aliasing known branches or marking all inputs
pub fn if_op_path_reduce<D: Discretization, F>(
    machine: &Machine<D>,
    idx: usize,
    mut mark: F,
) -> PathOutcome
where
    F: FnMut(usize),
{
    let instr = &machine.instructions[idx].data;

    if let InstructionData::Ternary {
        arg1, arg2, arg3, ..
    } = instr
    {
        if let Some(value) = machine.registers[*arg1].known_bool() {
            let (pos, reg) = if value { (1, *arg2) } else { (2, *arg3) };
            mark_inputs(&mut mark, [reg]);
            return PathOutcome::alias(pos);
        }
        mark_inputs(&mut mark, [*arg1, *arg2, *arg3]);
        return PathOutcome::execute(false);
    }

    PathOutcome::execute(true)
}

/// Handle min and max operations by aliasing definite comparisons or marking both inputs
pub fn minmax_path_reduce<D: Discretization, F>(
    machine: &Machine<D>,
    idx: usize,
    mut mark: F,
    is_max: bool,
) -> PathOutcome
where
    F: FnMut(usize),
{
    let instr = &machine.instructions[idx].data;
    if let InstructionData::Binary { lhs, rhs, .. } = instr {
        let lhs_val = &machine.registers[*lhs];
        let rhs_val = &machine.registers[*rhs];

        if lhs_val.error_flags() == ErrorFlags::none()
            && rhs_val.error_flags() == ErrorFlags::none()
        {
            let singleton = |v: &Ival| v.lo().total_cmp(v.hi()).is_eq();
            match (lhs_val.lo() > rhs_val.hi(), rhs_val.lo() > lhs_val.hi()) {
                (true, _) => {
                    let (pos, child) = if is_max { (0, *lhs) } else { (1, *rhs) };
                    mark(child);
                    return PathOutcome::alias(pos);
                }
                (_, true) => {
                    let (pos, child) = if is_max { (1, *rhs) } else { (0, *lhs) };
                    mark(child);
                    return PathOutcome::alias(pos);
                }
                _ if singleton(lhs_val) && singleton(rhs_val) && lhs_val.lo() == rhs_val.lo() => {
                    // Equal values can differ in sign at zero. Match the computed result.
                    let result = &machine.registers[idx];
                    for (pos, child, operand) in [(0, *lhs, lhs_val), (1, *rhs, rhs_val)] {
                        if result.lo().total_cmp(operand.lo()).is_eq()
                            && result.hi().total_cmp(operand.hi()).is_eq()
                        {
                            mark(child);
                            return PathOutcome::alias(pos);
                        }
                    }
                }
                _ => {
                    mark_inputs(&mut mark, [*lhs, *rhs]);
                    return PathOutcome::execute(false);
                }
            }
        }

        mark_inputs(&mut mark, [*lhs, *rhs]);
        return PathOutcome::execute(false);
    }

    PathOutcome::execute(true)
}
