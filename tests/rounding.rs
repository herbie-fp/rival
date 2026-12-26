use rival::{Discretization, ExpressionBuilder, Ival, MachineBuilder, OutputPolicy};
use rug::{Float, Integer, float::Round};

#[derive(Clone)]
struct Binary64;

impl Discretization for Binary64 {
    fn target(&self) -> u32 {
        53
    }
    fn convert(&self, _: usize, v: &Float) -> Float {
        Float::with_val(53, v)
    }
    fn distance(&self, _: usize, lo: &Float, hi: &Float) -> usize {
        let lo = lo.to_f64();
        let hi = hi.to_f64();
        if lo == hi {
            return 0;
        }
        let ordinal = |value: f64| {
            let bits = value.to_bits() as i64;
            if bits < 0 { !bits } else { bits }
        };
        ordinal(hi).wrapping_sub(ordinal(lo)).unsigned_abs() as usize
    }
}

fn point(value: Float) -> Ival {
    let mut result = Ival::from_lo_hi(value.clone(), value);
    result.set_immovable(true, true);
    result
}

#[test]
fn integer_rounding_encloses_exact_results_across_precision_and_sign() {
    let base: Integer = Integer::from(1) << 100u32;
    let operations: [(&str, fn(&mut Ival, &Ival)); 5] = [
        ("floor", Ival::floor_assign),
        ("ceil", Ival::ceil_assign),
        ("trunc", Ival::trunc_assign),
        ("round", Ival::round_assign),
        ("rint", Ival::rint_assign),
    ];

    for negative in [false, true] {
        for offset in [0i32, 1, 3] {
            for fraction in [0.0, 0.25, 0.5, 0.75] {
                let integer: Integer = base.clone() + offset;
                let mut x = Float::with_val(160, &integer);
                x += fraction;
                if negative {
                    x = -x;
                }
                let input = point(x);

                for (name, op) in operations {
                    let increment = match name {
                        "floor" => negative && fraction != 0.0,
                        "ceil" => !negative && fraction != 0.0,
                        "trunc" => false,
                        _ => fraction > 0.5 || (fraction == 0.5 && offset % 2 != 0),
                    };
                    let expected = if negative {
                        -(integer.clone() + i32::from(increment))
                    } else {
                        integer.clone() + i32::from(increment)
                    };
                    let lower = Float::with_val_round(53, &expected, Round::Down).0;
                    let upper = Float::with_val_round(53, &expected, Round::Up).0;
                    let mut actual = Ival::zero(53);
                    op(&mut actual, &input);
                    assert_eq!(
                        actual.lo(),
                        &lower,
                        "{name}({negative}, {offset}, {fraction}) lower"
                    );
                    assert_eq!(
                        actual.hi(),
                        &upper,
                        "{name}({negative}, {offset}, {fraction}) upper"
                    );
                    assert_eq!(actual.lo_immovable(), lower == upper);
                    assert_eq!(actual.hi_immovable(), lower == upper);
                }
            }
        }
    }
}

#[test]
fn round_and_rint_keep_ties_to_even() {
    for (input, expected) in [(2.5, 2), (3.5, 4), (-2.5, -2), (-3.5, -4)] {
        let input = point(Float::with_val(80, input));
        for op in [
            Ival::round_assign as fn(&mut Ival, &Ival),
            Ival::rint_assign,
        ] {
            let mut output = Ival::zero(53);
            op(&mut output, &input);
            assert_eq!(output.lo(), &expected);
            assert_eq!(output.hi(), &expected);
        }
    }
}

#[test]
fn rounding_interval_endpoints_follow_the_integer_function_at_many_precisions() {
    let base: Integer = Integer::from(1) << 80u32;
    let shifted = |offset: f64| {
        let mut value = Float::with_val(128, &base);
        value += offset;
        value
    };
    let positive = Ival::from_lo_hi(shifted(0.25), shifted(2.75));
    let negative = Ival::from_lo_hi(-shifted(2.75), -shifted(0.25));
    let crossing = Ival::from_lo_hi(-shifted(1.25), shifted(2.75));

    for precision in [2, 3, 7, 16, 53, 60, 81, 100] {
        for (case, input, low_sign, high_sign) in [
            (0, &positive, 1, 1),
            (1, &negative, -1, -1),
            (2, &crossing, -1, 1),
        ] {
            for (name, op) in [
                ("floor", Ival::floor_assign as fn(&mut Ival, &Ival)),
                ("ceil", Ival::ceil_assign),
                ("trunc", Ival::trunc_assign),
                ("round", Ival::round_assign),
                ("rint", Ival::rint_assign),
            ] {
                let (low_offset, high_offset) = match (case, name) {
                    (0, "floor") => (0, 2),
                    (0, "ceil") => (1, 3),
                    (0, "trunc") => (0, 2),
                    (0, _) => (0, 3),
                    (1, "floor") => (-3, -1),
                    (1, "ceil" | "trunc") => (-2, 0),
                    (1, _) => (-3, 0),
                    (2, "floor") => (-2, 2),
                    (2, "ceil") => (-1, 3),
                    (2, "trunc") => (-1, 2),
                    (2, _) => (-1, 3),
                    _ => unreachable!(),
                };
                let expected_low = Integer::from(low_sign * &base) + low_offset;
                let expected_high = Integer::from(high_sign * &base) + high_offset;
                let lower = Float::with_val_round(precision, &expected_low, Round::Down).0;
                let upper = Float::with_val_round(precision, &expected_high, Round::Up).0;
                let mut actual = Ival::zero(precision);
                op(&mut actual, input);
                assert_eq!(actual.lo(), &lower, "{name} lower at {precision} bits");
                assert_eq!(actual.hi(), &upper, "{name} upper at {precision} bits");
            }
        }
    }
}

#[test]
fn round_large_sum_then_subtract_converges_to_one() {
    let mut exprs = ExpressionBuilder::new(["x"]);
    let x = exprs.variable("x").unwrap();
    let large = exprs.literal(Float::with_val(1024, Float::parse("1e300").unwrap()));
    let sum = exprs.add(large, x);
    let rounded = exprs.round(sum);
    let difference = exprs.sub(rounded, large);
    let mut machine = MachineBuilder::new(Binary64).build(&exprs, &[difference]);
    let result = machine
        .apply(
            &[point(Float::with_val(53, 1))],
            None,
            30,
            OutputPolicy::RequireAll,
        )
        .unwrap();
    assert!(result[0].lo() <= &1 && result[0].hi() >= &1);
    assert_eq!(result[0].lo().to_f64(), 1.0);
    assert_eq!(result[0].hi().to_f64(), 1.0);
}

#[test]
fn round_literal_avoids_double_rounding_at_binary64_midpoint() {
    let mut exprs = ExpressionBuilder::new([] as [&str; 0]);
    let literal = exprs.literal(Float::with_val(100, Integer::from(288230376151711777u64)));
    let rounded = exprs.round(literal);
    let mut machine = MachineBuilder::new(Binary64).build(&exprs, &[rounded]);
    let result = machine
        .apply(&[], None, 30, OutputPolicy::RequireAll)
        .unwrap();
    assert_eq!(result[0].lo().to_f64(), 288230376151711808.0);
    assert_eq!(result[0].hi().to_f64(), 288230376151711808.0);
}

#[test]
fn rint_of_fractional_point_converges() {
    let mut exprs = ExpressionBuilder::new(["x"]);
    let x = exprs.variable("x").unwrap();
    let rounded = exprs.rint(x);
    let mut machine = MachineBuilder::new(Binary64).build(&exprs, &[rounded]);
    let result = machine
        .apply(
            &[point(Float::with_val(53, 2.3))],
            None,
            10,
            OutputPolicy::RequireAll,
        )
        .unwrap();
    assert_eq!(result[0].lo(), &2);
    assert_eq!(result[0].hi(), &2);
}

#[test]
fn trunc_fmod_regression() {
    let mut exprs = ExpressionBuilder::new(["x"]);
    let x = exprs.variable("x").unwrap();
    let product = exprs.mul(x, x);
    let truncated = exprs.trunc(product);
    let remainder = exprs.fmod(truncated, x);
    let mut machine = MachineBuilder::new(Binary64).build(&exprs, &[remainder]);
    let input = point(Float::with_val(
        53,
        Float::parse("52754433096.77281").unwrap(),
    ));
    let outputs = machine
        .apply(&[input], None, 30, OutputPolicy::RequireAll)
        .unwrap();
    assert_eq!(outputs[0].lo().to_f64(), 40769253128.74817);
    assert_eq!(outputs[0].hi().to_f64(), 40769253128.74817);
}
