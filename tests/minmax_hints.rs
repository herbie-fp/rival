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
        usize::from(lo.to_f64().to_bits() != hi.to_f64().to_bits())
    }
}

#[test]
fn minmax_hints_preserve_signed_zero() {
    let mut exprs = ExpressionBuilder::new(["x", "y"]);
    let x = exprs.variable("x").unwrap();
    let y = exprs.variable("y").unwrap();
    let roots = [exprs.fmin(x, y), exprs.fmax(x, y)];
    let mut machine = MachineBuilder::new(Binary64).build(&exprs, &roots);
    let policy = OutputPolicy::RequireAll;
    let point = [Input::from(0.0), Input::from(-0.0)];
    for (lo, hi) in [(0.0, -0.0), (-1.0, 1.0)] {
        let rect = [
            InputRange::new(lo, 0.0).into(),
            InputRange::new(-0.0, hi).into(),
        ];
        let (_, hints, _) = machine.analyze_with_hints(&rect, None, policy).unwrap();
        let results = machine.apply(&point, Some(&hints), 5, policy).unwrap();
        for (result, expected) in results.iter().zip([-0.0_f64, 0.0]) {
            assert_eq!(result.lo().to_f64().to_bits(), expected.to_bits());
            assert_eq!(result.hi().to_f64().to_bits(), expected.to_bits());
        }
    }
}

#[test]
fn minmax_aliases_require_strict_order_or_equal_singletons() {
    use Hint::{Alias, Execute};
    let mut exprs = ExpressionBuilder::new(["x", "y"]);
    let x = exprs.variable("x").unwrap();
    let y = exprs.variable("y").unwrap();
    let roots = [exprs.fmin(x, y), exprs.fmax(x, y)];
    let mut machine = MachineBuilder::new(Binary64).build(&exprs, &roots);
    for (lhs, rhs, expected) in [
        ((3., 4.), (1., 2.), [Alias(1), Alias(0)]),
        ((1., 2.), (3., 4.), [Alias(0), Alias(1)]),
        ((2., 2.), (2., 2.), [Alias(0), Alias(0)]),
        ((0., 0.), (-0., -0.), [Alias(1), Alias(0)]),
        ((-0., -0.), (0., 0.), [Alias(0), Alias(1)]),
        ((-0., 0.), (0., 0.), [Execute, Execute]),
        ((1., 2.), (1., 2.), [Execute, Execute]),
        ((1., 2.), (2., 3.), [Execute, Execute]),
    ] {
        let rect = [lhs, rhs].map(|(lo, hi)| InputRange::new(lo, hi).into());
        let (_, hints, _) = machine
            .analyze_with_hints(&rect, None, OutputPolicy::RequireAll)
            .unwrap();
        assert!(
            hints.ends_with(&expected),
            "hints={hints:?}, expected={expected:?}, {lhs:?}, {rhs:?}"
        );
    }
}
