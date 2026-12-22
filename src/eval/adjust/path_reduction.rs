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
        InstructionData::Literal { .. }
        | InstructionData::Rational { .. }
        | InstructionData::Constant { .. } => PathOutcome::execute(true),
    }
}

/// Schedule the instruction that feeds the provided register for execution
pub(super) fn schedule_child<D: Discretization>(
    hints: &mut [Hint],
    machine: &Machine<D>,
    reg: usize,
) {
    if let Some(idx) = machine.register_to_instruction(reg)
        && !matches!(hints[idx], Hint::KnownBool(_) | Hint::Alias(_))
    {
        hints[idx] = Hint::Execute;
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
    let out_reg = machine.instruction_register(idx);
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
    let out_reg = machine.instruction_register(idx);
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

/// Choose an operand only when it represents the result throughout the rectangle.
fn minmax_alias(lhs: &Ival, rhs: &Ival, result: &Ival, is_max: bool) -> Option<u8> {
    if lhs.error_flags() != ErrorFlags::none() || rhs.error_flags() != ErrorFlags::none() {
        return None;
    }

    if lhs.lo() > rhs.hi() {
        return Some(if is_max { 0 } else { 1 });
    }
    if rhs.lo() > lhs.hi() {
        return Some(if is_max { 1 } else { 0 });
    }

    // lhs == rhs requires equal singletons. total_cmp distinguishes -0 from +0.
    let singleton = |v: &Ival| v.lo().total_cmp(v.hi()).is_eq();
    if singleton(lhs) && singleton(rhs) && lhs.lo() == rhs.lo() {
        for (pos, operand) in [(0, lhs), (1, rhs)] {
            if result.lo().total_cmp(operand.lo()).is_eq()
                && result.hi().total_cmp(operand.hi()).is_eq()
            {
                return Some(pos);
            }
        }
    }
    None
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

        if let Some(pos) = minmax_alias(
            lhs_val,
            rhs_val,
            &machine.registers[machine.instruction_register(idx)],
            is_max,
        ) {
            mark(if pos == 0 { *lhs } else { *rhs });
            return PathOutcome::alias(pos);
        }

        mark_inputs(&mut mark, [*lhs, *rhs]);
        return PathOutcome::execute(false);
    }

    PathOutcome::execute(true)
}
