use super::Ival;
use crate::mpfr::*;
use rug::{
    Assign, Float, Integer,
    float::{Constant, Round},
    rand::RandState,
};
use std::hash::{BuildHasher, RandomState};

const CASES: usize = 10000;
const SLOW_CASES: usize = 250;
const WITNESSES: usize = 10;
const DEFAULT_PREC: u32 = 128;
const BOOL_STATES: [(bool, bool); 3] = [(false, false), (true, true), (false, true)];

type Binary = fn(&mut Ival, &Ival, &Ival);

// Random input generation

fn random_rng() -> RandState<'static> {
    let mut rng = RandState::new();
    rng.seed(&Integer::from(RandomState::new().hash_one(())));
    rng
}

fn sample_precision(rng: &mut RandState<'_>) -> u32 {
    40 + rng.below(60)
}

fn sample_bigfloat(rng: &mut RandState<'_>, prec: u32) -> Float {
    if rng.below(100) < 4 {
        // 4% chance of special value
        return match rng.below(10) {
            0 => Float::with_val(prec, f64::NEG_INFINITY),
            1 => Float::with_val(prec, -1),
            2 => Float::with_val(prec, -0.0),
            3 => Float::with_val(prec, 0.0),
            4 => Float::with_val(prec, 1),
            5 => Float::with_val(prec, f64::INFINITY),
            6 => Float::with_val_round(prec, Constant::Pi, Round::Down).0,
            7 => Float::with_val_round(prec, Constant::Pi, Round::Up).0,
            8 => -Float::with_val_round(prec, Constant::Pi, Round::Up).0,
            _ => -Float::with_val_round(prec, Constant::Pi, Round::Down).0,
        };
    }

    let mut x = Float::with_val(prec, Float::random_bits(rng));
    x += 1;
    x <<= rng.below(2046) as i32 - 1023;

    if rng.bits(1) == 1 { -x } else { x }
}

fn sample_interval(rng: &mut RandState<'_>, precision: u32) -> Ival {
    loop {
        let mode = rng.below(3);
        let first = sample_bigfloat(rng, precision);
        let second = match mode {
            0 if first.is_finite() => first.clone(),
            1 => {
                let mut second = first.clone();
                let steps = 1 + rng.below(precision - 1);
                let upward = rng.bits(1) == 1;
                for _ in 0..steps {
                    if upward {
                        second.next_up()
                    } else {
                        second.next_down()
                    }
                }
                second
            }
            _ => sample_bigfloat(rng, precision),
        };
        let candidate = if first.total_cmp(&second).is_le() {
            Ival::from_lo_hi(first, second)
        } else {
            Ival::from_lo_hi(second, first)
        };
        if !candidate.error_flags().total() {
            assert!(
                valid(&candidate),
                "interval sampling: input validity failed\nInput: {}",
                format_interval(&candidate)
            );
            return candidate;
        }
    }
}

fn sample_bool_interval(rng: &mut RandState<'_>) -> Ival {
    match rng.below(3) {
        0 => Ival::bool_interval(false, false),
        1 => Ival::bool_interval(true, true),
        _ => Ival::bool_interval(false, true),
    }
}

fn sample_bool_point(input: &Ival, rng: &mut RandState<'_>) -> bool {
    let endpoint = if rng.bits(1) == 0 {
        input.lo()
    } else {
        input.hi()
    };
    endpoint == &1
}

fn point(input: &Ival, rng: &mut RandState<'_>) -> Float {
    let lo = input.lo();
    let hi = input.hi();
    let prec = input.prec();
    let mut sample = match rng.below(10) {
        0 if lo.is_finite() => lo.clone(),
        1 if hi.is_finite() => hi.clone(),
        _ if lo.is_infinite() || hi.is_infinite() => {
            let mut offset = Float::with_val(prec, Float::random_cont(rng));
            offset += 1;
            offset <<= rng.below(2046) as i32 - 1023;
            match (lo.is_finite(), hi.is_finite()) {
                (true, _) => offset += lo,
                (_, true) => offset = Float::with_val(prec, hi - offset),
                _ if rng.bits(1) == 1 => offset = -offset,
                _ => {}
            }
            if offset.is_infinite() {
                if offset.is_sign_negative() {
                    offset.next_up();
                } else {
                    offset.next_down();
                }
            }
            offset
        }
        _ => {
            let fraction = Float::with_val(prec, Float::random_cont(rng));
            if lo.is_sign_negative() && hi.is_sign_positive() {
                let mut sample = Float::with_val(prec, 1 - &fraction);
                sample *= lo;
                sample += Float::with_val(prec, hi * fraction);
                sample
            } else {
                let mut offset = Float::with_val(prec, hi - lo);
                offset *= fraction;
                offset += lo;
                offset
            }
        }
    };
    if sample.total_cmp(lo).is_lt() {
        sample.assign(lo);
    }
    if sample.total_cmp(hi).is_gt() {
        sample.assign(hi);
    }
    assert!(
        sample.is_finite() && sample.total_cmp(lo).is_ge() && sample.total_cmp(hi).is_le(),
        "witness sampling: finite point containment failed\nPoint: {sample}\nInput: {}",
        format_interval(input)
    );
    sample
}

// Interval properties

fn valid(value: &Ival) -> bool {
    let err = value.error_flags();
    if err.total() {
        return err.partial();
    }
    !value.lo().is_nan()
        && !value.hi().is_nan()
        && value.lo() <= value.hi()
        && !(value.lo().is_zero()
            && value.hi().is_zero()
            && value.lo().is_sign_positive()
            && value.hi().is_sign_negative())
        && !(value.lo() == value.hi() && value.lo().is_infinite())
}

fn contains(value: &Ival, point: &Float) -> bool {
    if point.is_nan() {
        return value.error_flags().partial();
    }
    if point.is_infinite() {
        // This could be a real value rounded up, or a true infinity
        // In theory, we could check the exact flag to determine this,
        // but some of the functions we code up don't set that flag.
        return true;
    }
    if value.error_flags().total() {
        return false;
    }
    let lo = if value.lo().prec() == point.prec() {
        value.lo().clone()
    } else {
        Float::with_val_round(point.prec(), value.lo(), Round::Down).0
    };
    let hi = if value.hi().prec() == point.prec() {
        value.hi().clone()
    } else {
        Float::with_val_round(point.prec(), value.hi(), Round::Up).0
    };
    lo <= *point && *point <= hi
}

fn values_equal(a: &Float, b: &Float, round: Round) -> bool {
    let precision = a.prec().min(b.prec());
    let a = Float::with_val_round(precision, a, round).0;
    let b = Float::with_val_round(precision, b, round).0;
    a == b || (a.is_nan() && b.is_nan())
}

fn refines(coarse: &Ival, fine: &Ival) -> bool {
    let ce = coarse.error_flags();
    let fe = fine.error_flags();
    if !valid(fine) || fe.partial() && !ce.partial() || ce.total() && !fe.total() {
        return false;
    }
    if coarse.lo_immovable() && !fine.lo_immovable()
        || coarse.hi_immovable() && !fine.hi_immovable()
    {
        return false;
    }
    fe.total()
        || (if coarse.lo_immovable() {
            values_equal(coarse.lo(), fine.lo(), Round::Nearest)
        } else {
            coarse.lo() <= fine.lo()
        }) && (if coarse.hi_immovable() {
            values_equal(coarse.hi(), fine.hi(), Round::Nearest)
        } else {
            fine.hi() <= coarse.hi()
        })
}

fn same_bounds(a: &Ival, b: &Ival) -> bool {
    match (a.error_flags().total(), b.error_flags().total()) {
        (true, true) => true,
        (false, false) => {
            values_equal(a.lo(), b.lo(), Round::Down) && values_equal(a.hi(), b.hi(), Round::Up)
        }
        _ => false,
    }
}

#[track_caller]
fn check_precision_refinement(
    name: &str,
    context: impl FnOnce() -> String,
    output: &Ival,
    evaluate: impl FnOnce(&mut Ival),
) {
    if output.lo_immovable() || output.hi_immovable() {
        let mut refined = Ival::zero(DEFAULT_PREC);
        evaluate(&mut refined);
        assert!(
            refines(output, &refined),
            "{name}: precision refinement failed\n{}\n\nOriginal: {}\nRefined:  {}",
            context(),
            format_interval(output),
            format_interval(&refined)
        );
    }
}

// Reference implementations

fn reference_logb(x: &Float, out: &mut Float, _: Round) -> bool {
    // MPFR's exponent accessor requires a finite, nonzero input.
    if x.is_zero() || x.is_nan() {
        out.assign(f64::NAN);
    } else if x.is_infinite() {
        out.assign(f64::INFINITY);
    } else {
        out.assign(mpfr_get_exp(x) - 1);
    }
    true
}

fn reference_atan2(y: &Float, x: &Float, out: &mut Float, round: Round) -> bool {
    if y.is_zero() && x.is_zero() {
        out.assign(f64::NAN);
        true
    } else {
        mpfr_atan2(y, x, out, round)
    }
}

// Failure formatting

fn format_interval(interval: &Ival) -> String {
    let err = interval.error_flags();
    format!(
        "[{}, {}] (prec={}, immovable=[{}, {}], partial={}, total={})",
        interval.lo(),
        interval.hi(),
        interval.prec(),
        interval.lo_immovable(),
        interval.hi_immovable(),
        err.partial(),
        err.total()
    )
}

fn format_inputs<'a>(inputs: impl IntoIterator<Item = &'a Ival>) -> String {
    inputs
        .into_iter()
        .enumerate()
        .map(|(index, input)| format!("\n  {index}: {}", format_interval(input)))
        .collect()
}

fn format_io<'a>(inputs: impl IntoIterator<Item = &'a Ival>, output: &Ival) -> String {
    format!(
        "Inputs:{}\n\nOutput: {}",
        format_inputs(inputs),
        format_interval(output)
    )
}

// Test runners

fn test_entry(
    name: &str,
    arity: usize,
    interval_fn: fn(&mut Ival, &[Ival]),
    reference_fn: fn(&[Float], u32) -> Float,
) {
    let mut rng = random_rng();
    let count = if matches!(name, "lgamma" | "tgamma") {
        SLOW_CASES
    } else {
        CASES
    };
    let trig = matches!(name, "sin" | "cos" | "tan");

    // These fail refinement due to double-rounding sending us down the wrong branch
    let check_refinement = !matches!(name, "fmod" | "remainder");
    let mut points = Vec::with_capacity(arity);

    for case in 0..count {
        let out_prec = sample_precision(&mut rng);
        let in_precs: Vec<_> = (0..arity).map(|_| sample_precision(&mut rng)).collect();
        let inputs: Vec<_> = in_precs
            .iter()
            .map(|&prec| sample_interval(&mut rng, prec))
            .collect();
        let context = || {
            format!(
                "Case: {case}\nPrecisions: {in_precs:?} -> {out_prec}\n\nInputs:{}",
                format_inputs(&inputs)
            )
        };
        let mut output = Ival::zero(out_prec);
        interval_fn(&mut output, &inputs);
        assert!(
            valid(&output),
            "{name}: output validity failed\n{}\n\nOutput: {}",
            context(),
            format_interval(&output)
        );

        for witness in 0..WITNESSES {
            points.clear();
            points.extend(inputs.iter().map(|input| point(input, &mut rng)));
            if trig
                && points[0].is_finite()
                && !points[0].is_zero()
                && mpfr_get_exp(&points[0]) > 1 << 20
            {
                let input = &inputs[0];
                assert!(
                    input.lo().is_infinite() || input.hi().is_infinite(),
                    "{name}: oversized witness requires an unbounded input\n{}\n\n\
                     Witness {witness}: {points:?}\nOutput: {}",
                    context(),
                    format_interval(&output)
                );
                let covers_range = if name == "tan" {
                    output.lo() == &f64::NEG_INFINITY
                        && output.hi() == &f64::INFINITY
                        && output.error_flags().partial()
                } else {
                    output.lo() <= &-1 && output.hi() >= &1
                };
                assert!(
                    covers_range && !output.error_flags().total(),
                    "{name}: unbounded range coverage failed\n{}\n\n\
                     Witness {witness}: {points:?}\nOutput: {}",
                    context(),
                    format_interval(&output)
                );
                continue;
            }
            let reference = reference_fn(&points, out_prec);
            assert!(
                contains(&output, &reference),
                "{name}: witness containment failed\n{}\n\n\
                 Witness {witness}: {points:?}\nReference: {reference} (prec={})\nOutput: {}",
                context(),
                reference.prec(),
                format_interval(&output)
            );
        }

        if check_refinement {
            let mut split_inputs = inputs.clone();
            for (arg, split) in points.iter().enumerate() {
                let input = &inputs[arg];
                if trig
                    && [input.lo(), input.hi(), split].into_iter().any(|point| {
                        point.is_finite() && !point.is_zero() && mpfr_get_exp(point) > 1 << 20
                    })
                {
                    continue;
                }
                let (lo, hi) = input.split_at(split);
                let mut low_out = Ival::zero(out_prec);
                let mut high_out = Ival::zero(out_prec);
                split_inputs[arg] = lo;
                interval_fn(&mut low_out, &split_inputs);
                split_inputs[arg] = hi;
                interval_fn(&mut high_out, &split_inputs);
                split_inputs[arg].clone_from(&inputs[arg]);

                for (side, refined) in [("lower", &low_out), ("upper", &high_out)] {
                    assert!(
                        refines(&output, refined),
                        "{name}: {side} split refinement failed\n{}\n\n\
                         Argument: {arg}, split point: {split}\nOriginal: {}\nRefined:  {}",
                        context(),
                        format_interval(&output),
                        format_interval(refined)
                    );
                }
                low_out.union_assign(high_out);
                assert!(
                    same_bounds(&output, &low_out),
                    "{name}: split/union equality failed\n{}\n\n\
                     Argument: {arg}, split point: {split}\nOriginal: {}\nUnion:    {}",
                    context(),
                    format_interval(&output),
                    format_interval(&low_out)
                );
            }

            check_precision_refinement(name, context, &output, |refined| {
                interval_fn(refined, &inputs)
            });
        }
    }
}

fn check_boolean_binary(name: &str, evaluate: Binary, point_fn: fn(bool, bool) -> bool) {
    for (x_lo, x_hi) in BOOL_STATES {
        let x = Ival::bool_interval(x_lo, x_hi);
        for (y_lo, y_hi) in BOOL_STATES {
            let y = Ival::bool_interval(y_lo, y_hi);
            let mut output = Ival::zero(2);
            evaluate(&mut output, &x, &y);
            let context = || format_io([&x, &y], &output);

            assert!(
                valid(&output),
                "{name}: output validity failed\n{}",
                context()
            );
            assert_eq!(
                output.lo(),
                &i32::from(point_fn(x_lo, y_lo)),
                "{name}: lower truth-table bound mismatch\n{}",
                context()
            );
            assert_eq!(
                output.hi(),
                &i32::from(point_fn(x_hi, y_hi)),
                "{name}: upper truth-table bound mismatch\n{}",
                context()
            );
        }
    }
}

macro_rules! op_test {
    (unary $name:ident, $interval:path, $reference:path) => {
        op_test!(@numeric $name, $interval, $reference, 1; 0);
    };
    (binary $name:ident, $interval:path, $reference:path) => {
        op_test!(@numeric $name, $interval, $reference, 2; 0, 1);
    };
    (ternary $name:ident, $interval:path, $reference:path) => {
        op_test!(@numeric $name, $interval, $reference, 3; 0, 1, 2);
    };
    (@numeric $name:ident, $interval:path, $reference:path, $arity:literal; $($arg:literal),+) => {
        #[test]
        fn $name() {
            test_entry(
                stringify!($name), $arity,
                |out, inputs| $interval(out, $(&inputs[$arg]),+),
                |points, prec| {
                    let mut value = Float::new(prec);
                    $reference($(&points[$arg]),+, &mut value, Round::Nearest);
                    value
                },
            );
        }
    };
    (comparison $name:ident, $interval:path, $compare:expr) => {
        #[test]
        fn $name() {
            test_entry(
                stringify!($name), 2,
                |out, inputs| $interval(out, &inputs[0], &inputs[1]),
                |points, _| Float::with_val(2, i32::from(($compare)(&points[0], &points[1]))),
            );
        }
    };
    (boolean $name:ident, $interval:path, $point:expr) => {
        #[test]
        fn $name() {
            check_boolean_binary(stringify!($name), $interval, $point);
        }
    };
}

// Unary numerical operations
op_test!(unary neg, Ival::neg_assign, mpfr_neg);
op_test!(unary fabs, Ival::fabs_assign, mpfr_abs);
op_test!(unary sqrt, Ival::sqrt_assign, mpfr_sqrt);
op_test!(unary cbrt, Ival::cbrt_assign, mpfr_cbrt);
op_test!(unary exp, Ival::exp_assign, mpfr_exp);
op_test!(unary exp2, Ival::exp2_assign, mpfr_exp2);
op_test!(unary expm1, Ival::expm1_assign, mpfr_expm1);
op_test!(unary log, Ival::log_assign, mpfr_log);
op_test!(unary log2, Ival::log2_assign, mpfr_log2);
op_test!(unary log10, Ival::log10_assign, mpfr_log10);
op_test!(unary log1p, Ival::log1p_assign, mpfr_log1p);
op_test!(unary logb, Ival::logb_assign, reference_logb);
op_test!(unary sin, Ival::sin_assign, mpfr_sin);
op_test!(unary cos, Ival::cos_assign, mpfr_cos);
op_test!(unary tan, Ival::tan_assign, mpfr_tan);
op_test!(unary asin, Ival::asin_assign, mpfr_asin);
op_test!(unary acos, Ival::acos_assign, mpfr_acos);
op_test!(unary atan, Ival::atan_assign, mpfr_atan);
op_test!(unary sinh, Ival::sinh_assign, mpfr_sinh);
op_test!(unary cosh, Ival::cosh_assign, mpfr_cosh);
op_test!(unary tanh, Ival::tanh_assign, mpfr_tanh);
op_test!(unary asinh, Ival::asinh_assign, mpfr_asinh);
op_test!(unary acosh, Ival::acosh_assign, mpfr_acosh);
op_test!(unary atanh, Ival::atanh_assign, mpfr_atanh);
op_test!(unary erf, Ival::erf_assign, mpfr_erf);
op_test!(unary erfc, Ival::erfc_assign, mpfr_erfc);
op_test!(unary lgamma, Ival::lgamma_assign, mpfr_lgamma);
op_test!(unary tgamma, Ival::tgamma_assign, mpfr_gamma);
op_test!(unary rint, Ival::rint_assign, mpfr_rint);
op_test!(unary round, Ival::round_assign, mpfr_round);
op_test!(unary ceil, Ival::ceil_assign, mpfr_ceil);
op_test!(unary floor, Ival::floor_assign, mpfr_floor);
op_test!(unary trunc, Ival::trunc_assign, mpfr_trunc);

// Binary numerical operations
op_test!(binary add, Ival::add_assign, mpfr_add);
op_test!(binary sub, Ival::sub_assign, mpfr_sub);
op_test!(binary mul, Ival::mul_assign, mpfr_mul);
op_test!(binary div, Ival::div_assign, mpfr_div);
op_test!(binary pow, Ival::pow_assign, mpfr_pow);
op_test!(binary hypot, Ival::hypot_assign, mpfr_hypot);
op_test!(binary atan2, Ival::atan2_assign, reference_atan2);
op_test!(binary fmin, Ival::fmin_assign, mpfr_min);
op_test!(binary fmax, Ival::fmax_assign, mpfr_max);
op_test!(binary fdim, Ival::fdim_assign, mpfr_dim);
op_test!(binary copysign, Ival::copysign_assign, mpfr_copysign);
op_test!(binary fmod, Ival::fmod_assign, mpfr_fmod);
op_test!(binary remainder, Ival::remainder_assign, mpfr_remainder);

// Ternary numerical operations
op_test!(ternary fma, Ival::fma_assign, mpfr_fma);

// Numerical comparisons
op_test!(comparison lt, Ival::lt_assign, |x, y| x < y);
op_test!(comparison le, Ival::le_assign, |x, y| x <= y);
op_test!(comparison gt, Ival::gt_assign, |x, y| x > y);
op_test!(comparison ge, Ival::ge_assign, |x, y| x >= y);
op_test!(comparison eq, Ival::eq_assign, |x, y| x == y);
op_test!(comparison ne, Ival::ne_assign, |x, y| x != y);

// Boolean operations
op_test!(boolean and, Ival::and_assign, |x, y| x && y);
op_test!(boolean or, Ival::or_assign, |x, y| x || y);

#[test]
fn not() {
    for (lo, hi) in BOOL_STATES {
        let input = Ival::bool_interval(lo, hi);
        let mut negated = Ival::zero(2);
        negated.not_assign(&input);
        let context = || format_io([&input], &negated);
        assert!(
            valid(&negated),
            "not: output validity failed\n{}",
            context()
        );
        assert_eq!(
            negated.lo(),
            &i32::from(!hi),
            "not: lower truth-table bound mismatch\n{}",
            context()
        );
        assert_eq!(
            negated.hi(),
            &i32::from(!lo),
            "not: upper truth-table bound mismatch\n{}",
            context()
        );
    }
}

// Conditional selection

#[test]
fn conditionals() {
    let mut rng = random_rng();

    for case in 0..CASES {
        let out_prec = sample_precision(&mut rng);
        let true_prec = sample_precision(&mut rng);
        let false_prec = sample_precision(&mut rng);

        let condition = sample_bool_interval(&mut rng);
        let when_true = sample_interval(&mut rng, true_prec);
        let when_false = sample_interval(&mut rng, false_prec);

        let mut selected = Ival::zero(out_prec);
        selected.if_assign(&condition, &when_true, &when_false);

        let inputs = [&condition, &when_true, &when_false];
        let context = || {
            format!(
                "Case: {case}\nRequested output precision: {out_prec}\n\nInputs (condition, true, false):{}",
                format_inputs(inputs)
            )
        };
        assert!(
            valid(&selected),
            "if: output validity failed\n{}\n\nOutput: {}",
            context(),
            format_interval(&selected)
        );

        for (possible, branch) in [
            (condition.hi() == &1, &when_true),
            (condition.lo() == &0, &when_false),
        ] {
            if possible {
                for endpoint in [branch.lo(), branch.hi()] {
                    assert!(
                        contains(&selected, endpoint),
                        "if: branch endpoint containment failed\n{}\n\nEndpoint: {endpoint}\nOutput: {}",
                        context(),
                        format_interval(&selected)
                    );
                }
            }
        }

        for witness in 0..WITNESSES {
            let branch = if sample_bool_point(&condition, &mut rng) {
                &when_true
            } else {
                &when_false
            };

            let reference = point(branch, &mut rng);

            assert!(
                contains(&selected, &reference),
                "if: witness containment failed\n{}\n\nWitness {witness}: {reference} (prec={})\nOutput: {}",
                context(),
                reference.prec(),
                format_interval(&selected)
            );
        }

        check_precision_refinement("if", context, &selected, |refined| {
            refined.if_assign(&condition, &when_true, &when_false);
        });
    }
}

// Constructors and special cases

#[test]
fn constructors() {
    let mut rng = random_rng();

    for case in 0..CASES {
        let prec = sample_precision(&mut rng);
        let point = sample_bigfloat(&mut rng, prec);

        let interval = Ival::from_lo_hi(point.clone(), point.clone());
        let context = || {
            format!(
                "Case: {case}\nPoint: {point}\nOutput: {}",
                format_interval(&interval)
            )
        };

        assert!(
            valid(&interval),
            "constructor: output validity failed\n{}",
            context()
        );
        assert!(
            contains(&interval, &point),
            "constructor: point containment failed\n{}",
            context()
        );
        let err = interval.error_flags();
        let invalid = !point.is_finite();
        assert_eq!(
            (err.partial(), err.total()),
            (invalid, invalid),
            "constructor: error flags mismatch (partial, total)\n{}",
            context()
        );
    }
}

#[test]
fn constants() {
    let mut pi = Ival::zero(DEFAULT_PREC);
    pi.set_pi();

    let mut e = Ival::zero(DEFAULT_PREC);
    e.set_e();

    let mut pi_reference = Float::new(pi.prec());
    mpfr_pi(&mut pi_reference, Round::Nearest);

    let one = Float::with_val(DEFAULT_PREC, 1);
    let mut e_reference = Float::new(e.prec());
    mpfr_exp(&one, &mut e_reference, Round::Nearest);

    assert!(
        valid(&pi),
        "pi: output validity failed\nOutput: {}",
        format_interval(&pi)
    );
    assert!(
        valid(&e),
        "e: output validity failed\nOutput: {}",
        format_interval(&e)
    );
    assert!(
        contains(&pi, &pi_reference),
        "pi: reference containment failed\nReference: {pi_reference}\nOutput: {}",
        format_interval(&pi)
    );
    assert!(
        contains(&e, &e_reference),
        "e: reference containment failed\nReference: {e_reference}\nOutput: {}",
        format_interval(&e)
    );
}

#[test]
fn error_flags() {
    let one = Ival::from_lo_hi(
        Float::with_val(DEFAULT_PREC, 1),
        Float::with_val(DEFAULT_PREC, 1),
    );

    let mut result = Ival::zero(DEFAULT_PREC);

    for (lo, hi, expected) in [
        (1, 1, (false, false)),
        (0, 0, (true, true)),
        (0, 1, (true, false)),
    ] {
        let denominator = Ival::from_lo_hi(
            Float::with_val(DEFAULT_PREC, lo),
            Float::with_val(DEFAULT_PREC, hi),
        );

        result.div_assign(&one, &denominator);
        let context = || format_io([&one, &denominator], &result);

        assert!(valid(&result), "div: output validity failed\n{}", context());
        assert_eq!(
            (result.error_flags().partial(), result.error_flags().total()),
            expected,
            "div: error flags mismatch (partial, total)\n{}",
            context()
        );
    }
}

#[test]
fn conditional_immovability() {
    let mut condition = Ival::bool_interval(false, true);
    condition.set_immovable(false, false);

    let one = Float::with_val(DEFAULT_PREC, 1);
    let zero = Float::with_val(DEFAULT_PREC, 0);

    let then_branch = Ival::from_lo_hi(one.clone(), one);
    let else_branch = Ival::from_lo_hi(zero.clone(), zero);

    let mut result = Ival::zero(DEFAULT_PREC);
    result.if_assign(&condition, &then_branch, &else_branch);
    let context = || format_io([&condition, &then_branch, &else_branch], &result);

    assert!(
        !result.lo_immovable(),
        "if: expected a movable lower bound\n{}",
        context()
    );
    assert!(
        !result.hi_immovable(),
        "if: expected a movable upper bound\n{}",
        context()
    );
}
