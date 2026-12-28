//! Original runtime values retained while input instructions are reevaluated.

use std::cmp::Ordering;

use rug::{
    Float, Integer, Rational,
    float::Round,
    ops::{AssignRound, Pow},
};

use crate::{ErrorFlags, Ival};

/// A string input could not be parsed as a number or integer fraction.
#[derive(Clone, Copy, Debug, PartialEq, Eq, thiserror::Error)]
#[error("expected a number, boolean, or integer fraction with a nonzero denominator")]
pub struct ParseIvalError;

/// A runtime value whose enclosure can be recomputed at a requested precision.
///
/// Strings retain their exact spelling, rationals retain their exact value,
/// and floating-point inputs retain their existing binary value.
#[derive(Clone, Debug)]
pub enum Input {
    Bool(bool),
    F64(f64),
    Float(Float),
    Integer(Integer),
    Rational(Rational),
    Text(String),
    Range(Box<InputRange>),
}

impl Input {
    /// Validate text once and retain its value for precision refinement.
    /// Numeric strings use the same syntax as [`crate::ExpressionBuilder::real_text`].
    /// Nonzero decimal values allow a scale of up to 10,000,000 in either
    /// direction after trimming trailing fractional zeros.
    /// Untyped runtime inputs also accept `true` and `false` in any ASCII case.
    pub fn parse_text(text: &str) -> Result<Self, ParseIvalError> {
        let text = text.trim();
        if text.eq_ignore_ascii_case("true") {
            Ok(Self::Bool(true))
        } else if text.eq_ignore_ascii_case("false") {
            Ok(Self::Bool(false))
        } else {
            parse_number(text)
        }
    }

    fn precision(&self, working_precision: u32) -> u32 {
        match self {
            Self::Bool(_) => 2,
            Self::F64(_) => f64::MANTISSA_DIGITS,
            Self::Float(value) => value.prec(),
            _ => working_precision,
        }
    }

    pub(crate) fn is_range(&self) -> bool {
        matches!(self, Self::Range(_))
    }

    pub(crate) fn assign_to_ival(
        &self,
        precision: u32,
        out: &mut Ival,
    ) -> Result<(), ParseIvalError> {
        match self {
            Self::Text(text) => Self::parse_text(text)?.assign_to_ival(precision, out),
            Self::Range(range) => {
                let precision = range
                    .lower
                    .precision(precision)
                    .max(range.upper.precision(precision));
                out.set_prec(precision);
                let lo = assign_endpoint(&range.lower, out.lo_mut(), Round::Down)?;
                let hi = assign_endpoint(&range.upper, out.hi_mut(), Round::Up)?;
                if out.lo() > out.hi() {
                    return Err(ParseIvalError);
                }
                // Intentional width must not look like a precision-stuck result.
                let fixed = out.lo() == out.hi() && lo.is_eq() && hi.is_eq();
                out.set_immovable(fixed, fixed);
                out.set_error_flags(input_error_flags(out));
                Ok(())
            }
            point => {
                out.set_prec(point.precision(precision));
                let lo = assign_endpoint(point, out.lo_mut(), Round::Down)?;
                let hi = assign_endpoint(point, out.hi_mut(), Round::Up)?;
                out.set_immovable(lo.is_eq(), hi.is_eq());
                out.set_error_flags(input_error_flags(out));
                Ok(())
            }
        }
    }
}

fn input_error_flags(value: &Ival) -> ErrorFlags {
    let (lo, hi) = (value.lo(), value.hi());
    if lo.is_nan() || hi.is_nan() || (lo == hi && lo.is_infinite()) {
        ErrorFlags::error()
    } else {
        ErrorFlags::none()
    }
}

/// A runtime interval specified by its lower and upper values.
#[derive(Clone, Debug)]
pub struct InputRange {
    pub lower: Input,
    pub upper: Input,
}

impl InputRange {
    pub fn new(lower: impl Into<Input>, upper: impl Into<Input>) -> Self {
        Self {
            lower: lower.into(),
            upper: upper.into(),
        }
    }
}

fn unsigned(text: &str) -> &str {
    text.strip_prefix(['+', '-']).unwrap_or(text)
}

fn is_digits(text: &str) -> bool {
    !text.is_empty() && text.bytes().all(|b| b.is_ascii_digit())
}

fn parse_integer(text: &str) -> Result<Integer, ParseIvalError> {
    let text = text.trim();
    if !is_digits(unsigned(text)) {
        return Err(ParseIvalError);
    }
    text.parse().map_err(|_| ParseIvalError)
}

// Rational cannot represent negative zero.
fn signed_zero(negative: bool) -> Input {
    Input::F64(if negative { -0.0 } else { 0.0 })
}

fn parse_number(text: &str) -> Result<Input, ParseIvalError> {
    let negative = text.starts_with('-');
    if let Some((n, d)) = text.split_once('/') {
        let n = parse_integer(n)?;
        let d = parse_integer(d)?;
        if d == 0 {
            return Err(ParseIvalError);
        }
        if n == 0 {
            return Ok(signed_zero(negative ^ (d < 0)));
        }
        return Ok(Input::Rational(Rational::from((n, d))));
    }
    let body = unsigned(text);
    if body.eq_ignore_ascii_case("nan") {
        return Ok(Input::F64(f64::NAN));
    }
    if body.eq_ignore_ascii_case("inf") || body.eq_ignore_ascii_case("infinity") {
        return Ok(Input::F64(if negative {
            f64::NEG_INFINITY
        } else {
            f64::INFINITY
        }));
    }

    parse_decimal(body, negative)
}

// Bound the power of ten allocated for an exact decimal.
const MAX_DECIMAL_SCALE: u32 = 10_000_000;

fn parse_decimal(body: &str, negative: bool) -> Result<Input, ParseIvalError> {
    let (mantissa, exponent) = body.split_once(['e', 'E']).unwrap_or((body, "0"));
    if !is_digits(unsigned(exponent)) {
        return Err(ParseIvalError);
    }
    let (whole, fraction) = mantissa.split_once('.').unwrap_or((mantissa, ""));
    // Supply the implicit leading zero in ".00" before trimming.
    let whole = if whole.is_empty() && !fraction.is_empty() {
        "0"
    } else {
        whole
    };
    let fraction = fraction.trim_end_matches('0');
    let joined;
    let significand = if fraction.is_empty() {
        whole
    } else {
        joined = format!("{whole}{fraction}");
        &joined
    };
    if !is_digits(significand) {
        return Err(ParseIvalError);
    }
    let mut digits = significand.parse::<Integer>().map_err(|_| ParseIvalError)?;
    if digits == 0 {
        return Ok(signed_zero(negative));
    }
    if negative {
        digits = -digits;
    }
    // A decimal represents the signed significand times 10^(exponent - fractional digits).
    let scale = exponent
        .parse::<i64>()
        .map_err(|_| ParseIvalError)?
        .checked_sub(fraction.len() as i64)
        .ok_or(ParseIvalError)?;
    let power = u32::try_from(scale.unsigned_abs()).map_err(|_| ParseIvalError)?;
    if power > MAX_DECIMAL_SCALE {
        return Err(ParseIvalError);
    }
    if scale == 0 {
        return Ok(Input::Rational(Rational::from(digits)));
    }
    let factor = Integer::from(10).pow(power);
    Ok(Input::Rational(if scale < 0 {
        Rational::from((digits, factor))
    } else {
        Rational::from(digits * factor)
    }))
}

fn assign_endpoint(
    input: &Input,
    out: &mut Float,
    round: Round,
) -> Result<Ordering, ParseIvalError> {
    Ok(match input {
        Input::Bool(value) => out.assign_round(value, round),
        Input::F64(value) => out.assign_round(value, round),
        Input::Float(value) => out.assign_round(value, round),
        Input::Integer(value) => out.assign_round(value, round),
        Input::Rational(value) => out.assign_round(value, round),
        Input::Text(value) => return assign_endpoint(&Input::parse_text(value)?, out, round),
        Input::Range(_) => return Err(ParseIvalError),
    })
}

macro_rules! from_input {
    ($($ty:ty => $variant:ident),+ $(,)?) => {$(
        impl From<$ty> for Input {
            fn from(value: $ty) -> Self { Self::$variant(value.into()) }
        }
    )+};
}
from_input!(
    bool => Bool,
    f32 => F64,
    f64 => F64,
    Float => Float,
    Integer => Integer,
    Rational => Rational,
    String => Text,
    &str => Text,
    InputRange => Range,
    i8 => Integer,
    i16 => Integer,
    i32 => Integer,
    i64 => Integer,
    i128 => Integer,
    isize => Integer,
    u8 => Integer,
    u16 => Integer,
    u32 => Integer,
    u64 => Integer,
    u128 => Integer,
    usize => Integer,
);

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ExpressionBuilder;

    #[test]
    fn boolean_words_are_only_valid_as_inputs() {
        let mut builder = ExpressionBuilder::new(["x"]);
        for (text, expected) in [
            (" true ", true),
            ("false", false),
            ("TRUE", true),
            ("FALSE", false),
            ("TrUe", true),
            (" FaLsE ", false),
        ] {
            assert!(matches!(Input::parse_text(text), Ok(Input::Bool(b)) if b == expected));
            assert!(builder.real_text(text).is_err());
        }
    }

    #[test]
    fn exact_decimal_and_fraction() {
        for text in ["12.50e-2", " .125 ", "125e-3", "-1 / -8"] {
            let Input::Rational(value) = Input::parse_text(text).unwrap() else {
                panic!("{text}")
            };
            assert_eq!(value, Rational::from((1, 8)));
        }
        let Input::Rational(value) = Input::parse_text("-1.23e-2").unwrap() else {
            panic!()
        };
        assert_eq!(value, Rational::from((-123, 10000)));
    }

    #[test]
    fn rejects_malformed_text_on_both_paths() {
        let mut builder = ExpressionBuilder::new(["x"]);
        for text in [
            "", ".", "1_0", "1__0", "1._0", "1 e2", "2/0", "--2", "1/2/3", "NaN1", "1@3",
        ] {
            assert!(builder.real_text(text).is_err(), "{text}");
            assert!(Input::parse_text(text).is_err(), "{text}");
        }
    }

    #[test]
    fn decimal_scale_ignores_trailing_fractional_zeros() {
        for text in ["1e10000000", "1.00e-10000000", "1.20e-9999999"] {
            assert!(Input::parse_text(text).is_ok(), "{text}");
        }
        for text in [
            "1e10000001",
            "1.00e10000001",
            "1e-10000001",
            "1.2e-10000000",
        ] {
            assert!(Input::parse_text(text).is_err(), "{text}");
        }
    }

    #[test]
    fn large_exponents_remain_exact() {
        let Input::Rational(value) = Input::parse_text("-1e-5000").unwrap() else {
            panic!()
        };
        assert_eq!(value, Rational::from((-1, Integer::from(10).pow(5000))));
        assert!(Input::parse_text("1e4294967296").is_err());
        assert!(Input::parse_text("1e-9223372036854775808").is_err());
    }

    #[test]
    fn mpfr_point_keeps_source_precision() {
        let value: Float = 1 + (Float::with_val(2048, 1) >> 1000u32);
        let input = Input::Float(value.clone());
        let mut out = Ival::zero(60);
        for requested in [60, 4096] {
            input.assign_to_ival(requested, &mut out).unwrap();
            assert_eq!(out.lo(), &value);
            assert_eq!(out.hi(), &value);
            assert_eq!(out.lo().prec(), 2048);
            assert_eq!(out.hi().prec(), 2048);
            assert!(out.lo_immovable() && out.hi_immovable());
        }
    }

    #[test]
    fn f64_point_is_exact_at_binary64_precision() {
        for value in [
            f64::from_bits(1),
            1.0 + f64::EPSILON,
            f64::INFINITY,
            f64::NAN,
        ] {
            let input = Input::F64(value);
            let mut out = Ival::zero(2);
            input.assign_to_ival(2, &mut out).unwrap();
            assert_eq!(out.lo().prec(), f64::MANTISSA_DIGITS);
            assert_eq!(out.hi().prec(), f64::MANTISSA_DIGITS);
            assert!(out.lo_immovable() && out.hi_immovable());
            if value.is_finite() {
                assert_eq!(out.lo(), &value);
                assert_eq!(out.hi(), &value);
                assert!(!out.error_flags().total());
            } else {
                assert!(out.error_flags().total());
            }
        }
    }

    #[test]
    fn boolean_point_is_exact_at_minimum_precision() {
        for value in [false, true] {
            let input = Input::Bool(value);
            let mut out = Ival::zero(60);
            input.assign_to_ival(60, &mut out).unwrap();
            assert_eq!(out.prec(), 2);
            assert_eq!(out.lo(), &Float::with_val(2, value));
            assert_eq!(out.hi(), &Float::with_val(2, value));
            assert!(out.lo_immovable() && out.hi_immovable());
        }
    }

    #[test]
    fn point_flags_follow_rounding_on_reuse() {
        let mut out = Ival::zero(8);
        for (input, exact) in [
            (Input::from(Rational::from((1, 3))), false),
            (Input::from("1.25"), true),
            (Input::from(257), false),
            (Input::from(Rational::from((1, 2))), true),
            (Input::from("1/3"), false),
            (Input::from(42), true),
        ] {
            input.assign_to_ival(8, &mut out).unwrap();
            assert_eq!(out.lo_immovable(), exact);
            assert_eq!(out.hi_immovable(), exact);
            assert_eq!(out.error_flags(), ErrorFlags::none());
        }
    }

    #[test]
    fn range_errors_match_interval_constructor() {
        let mut out = Ival::zero(64);
        for (lo, hi) in [
            (f64::NAN, 1.0),
            (1.0, f64::NAN),
            (f64::INFINITY, f64::INFINITY),
            (f64::NEG_INFINITY, f64::NEG_INFINITY),
            (f64::NEG_INFINITY, f64::INFINITY),
        ] {
            let expected = Ival::from_lo_hi(Float::with_val(64, lo), Float::with_val(64, hi));
            Input::from(InputRange::new(lo, hi))
                .assign_to_ival(64, &mut out)
                .unwrap();
            assert_eq!(out.error_flags(), expected.error_flags());
        }
    }

    #[test]
    fn range_uses_maximum_endpoint_precision() {
        let mut out = Ival::zero(64);
        let x = 1.0 + f64::EPSILON;
        for (range, working, expected) in [
            (InputRange::new(false, true), 64, 2),
            (InputRange::new(x, x), 4, 53),
            (InputRange::new(true, x), 4, 53),
            (InputRange::new(0.0, "1/3"), 80, 80),
            (InputRange::new(0, Rational::from((1, 3))), 96, 96),
            (
                InputRange::new(Float::with_val(80, 0), Float::with_val(120, 1)),
                256,
                120,
            ),
        ] {
            Input::from(range)
                .assign_to_ival(working, &mut out)
                .unwrap();
            assert_eq!(out.lo().prec(), expected);
            assert_eq!(out.hi().prec(), expected);
        }
    }

    #[test]
    fn mpfr_range_preserves_exact_bounds() {
        let x: Float = 1 + (Float::with_val(256, 1) >> 200u32);
        let mut out = Ival::zero(64);
        Input::from(InputRange::new(x.clone(), x.clone()))
            .assign_to_ival(64, &mut out)
            .unwrap();
        assert_eq!(out.lo(), &x);
        assert_eq!(out.hi(), &x);
        assert!(out.lo_immovable() && out.hi_immovable());
        assert!(
            Input::from(InputRange::new(x, 1.0))
                .assign_to_ival(64, &mut out)
                .is_err()
        );
    }
}
