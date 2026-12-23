use rival::{
    Discretization, ExpressionBuilder, Hint, Input, InputRange, MachineBuilder, OutputPolicy,
};
use rug::Float;

#[derive(Clone)]
struct Binary64;

impl Discretization for Binary64 {
    fn target(&self) -> u32 {
        53
    }

    fn convert(&self, _: usize, value: &Float) -> Float {
        Float::with_val(53, value)
    }

    fn distance(&self, _: usize, lo: &Float, hi: &Float) -> usize {
        lo.to_f64().to_bits().abs_diff(hi.to_f64().to_bits()) as usize
    }
}

#[test]
fn reused_alias_refines_the_selected_branch() {
    let mut exprs = ExpressionBuilder::new(["b", "x", "y"]);
    let b = exprs.variable("b").unwrap();
    let x = exprs.variable("x").unwrap();
    let y = exprs.variable("y").unwrap();
    let one = exprs.literal(Float::with_val(53, 1));
    let zero = exprs.literal(Float::with_val(53, 0));
    let sum = exprs.add(x, one);
    let positive = exprs.gt(b, zero);

    // 1 + x is just above the midpoint between two binary64 values.
    let mut near = Float::with_val(128, 1) >> 53u32;
    near += Float::with_val(128, 1) >> 100u32;

    let min = exprs.fmin(sum, y);
    for (root, other, stale) in [
        (exprs.if_else(b, sum, y), 3, 0),
        (exprs.if_else(positive, sum, y), 3, 0),
        (min, 3, 0),
        (exprs.if_else(b, min, y), 3, 0),
        (exprs.fmax(sum, y), 0, 3),
    ] {
        let mut machine = MachineBuilder::new(Binary64).build(&exprs, &[root]);
        let rect = [
            InputRange::new(true, true).into(),
            InputRange::new(0, 1).into(),
            InputRange::new(other, other).into(),
        ];
        let policy = OutputPolicy::RequireAll;
        let (_, hints, _) = machine.analyze_with_hints(&rect, None, policy).unwrap();

        assert!(hints.iter().any(|hint| matches!(hint, Hint::Alias(_))));

        // An unrelated call changes the registers that the hinted call skips.
        let unrelated = [Input::from(false), 1.into(), stale.into()];
        machine.apply(&unrelated, None, 5, policy).unwrap();

        let point = [Input::from(true), near.clone().into(), other.into()];
        let result = machine.apply(&point, Some(&hints), 5, policy).unwrap();
        assert_eq!(result[0].lo().to_f64(), 1.0 + f64::EPSILON);
    }
}

#[test]
fn reused_hints_preserve_assertion_failures() {
    let mut exprs = ExpressionBuilder::new(["b"]);
    let b = exprs.variable("b").unwrap();
    let root = exprs.assert(b);
    let mut machine = MachineBuilder::new(Binary64).build(&exprs, &[root]);
    let policy = OutputPolicy::RequireAll;
    let rect = [InputRange::new(false, false).into()];

    let (status, hints, _) = machine.analyze_with_hints(&rect, None, policy).unwrap();
    assert_eq!(status.lo(), &1);
    let (reused, _, _) = machine
        .analyze_with_hints(&rect, Some(&hints), policy)
        .unwrap();
    assert_eq!(reused.lo(), &1);
    assert!(matches!(
        machine.apply(&[false.into()], Some(&hints), 5, policy),
        Err(rival::RivalError::InvalidInput)
    ));
}

#[test]
fn alias_does_not_raise_precision_of_an_independent_output() {
    let mut exprs = ExpressionBuilder::new(["b", "x", "y"]);
    let b = exprs.variable("b").unwrap();
    let x = exprs.variable("x").unwrap();
    let y = exprs.variable("y").unwrap();
    let z = exprs.sqrt(y);
    let root = exprs.if_else(b, x, z);
    // With 512 slack bits, x needs 572 bits. Passing that slack through z
    // to y would request 574 bits and hit the precision limit.
    let mut machine = MachineBuilder::new(Binary64)
        .max_precision(573)
        .build(&exprs, &[root, z]);
    let rect = [
        InputRange::new(true, true).into(),
        InputRange::new(1, 2).into(),
        InputRange::new(0, 1).into(),
    ];
    let policy = OutputPolicy::RequireAll;
    let (_, hints, _) = machine.analyze_with_hints(&rect, None, policy).unwrap();
    assert!(hints.iter().any(|hint| matches!(hint, Hint::Alias(1))));

    // Just above the midpoint between 1 and the next binary64 value.
    let point = [
        Input::from(true),
        "1.000000000000000111022302462516".into(),
        "1/3".into(),
    ];
    let result = machine.apply(&point, Some(&hints), 5, policy).unwrap();
    assert_eq!(result[0].lo().to_f64(), 1.0 + f64::EPSILON);
    assert_eq!(result[1].lo().to_f64(), (1.0_f64 / 3.0).sqrt());
}
