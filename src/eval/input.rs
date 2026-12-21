//! Original runtime values retained while input instructions are reevaluated.

use std::cmp::Ordering;

use rug::{Float, Integer, Rational, float::Round, ops::AssignRound};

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
        Input::Text(value) => {
            let value = value.trim();
            match value {
                "true" => out.assign_round(&true, round),
                "false" => out.assign_round(&false, round),
                _ if value.contains('/') => {
                    let (numerator, denominator) = value.split_once('/').ok_or(ParseIvalError)?;
                    let numerator = numerator
                        .trim()
                        .parse::<Integer>()
                        .map_err(|_| ParseIvalError)?;
                    let denominator = denominator
                        .trim()
                        .parse::<Integer>()
                        .map_err(|_| ParseIvalError)?;
                    if denominator == 0 {
                        return Err(ParseIvalError);
                    }
                    out.assign_round(&Rational::from((numerator, denominator)), round)
                }
                _ => out.assign_round(Float::parse(value).map_err(|_| ParseIvalError)?, round),
            }
        }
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
