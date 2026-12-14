//! Original runtime values retained while input instructions are reevaluated.

use std::cmp::Ordering;

use rug::{Assign, Float, Integer, Rational, float::Round, ops::AssignRound};

use crate::{ErrorFlags, IntoIval, Ival, ParseIvalError};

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
    pub(crate) fn is_range(&self) -> bool {
        matches!(self, Self::Range(_))
    }

    pub(crate) fn assign_to_ival(
        &self,
        precision: u32,
        out: &mut Ival,
    ) -> Result<(), ParseIvalError> {
        macro_rules! assign_numeric {
            ($value:expr) => {{
                out.assign_value(precision, $value);
                Ok(())
            }};
        }

        match self {
            Input::Bool(value) => {
                out.set_prec(2);
                out.lo_mut().assign(*value);
                out.hi_mut().assign(*value);
                out.set_immovable(true, true);
                out.set_error_flags(ErrorFlags::none());
                Ok(())
            }
            Input::F64(value) => {
                out.set_prec(f64::MANTISSA_DIGITS);
                out.lo_mut().assign(*value);
                out.hi_mut().assign(*value);
                out.set_immovable(true, true);
                out.set_error_flags(if value.is_finite() {
                    ErrorFlags::none()
                } else {
                    ErrorFlags::error()
                });
                Ok(())
            }
            Input::Float(value) => {
                out.lo_mut().clone_from(value);
                out.hi_mut().clone_from(value);
                out.set_immovable(true, true);
                out.set_error_flags(if value.is_finite() {
                    ErrorFlags::none()
                } else {
                    ErrorFlags::error()
                });
                Ok(())
            }
            Input::Integer(value) => assign_numeric!(value),
            Input::Rational(value) => assign_numeric!(value),
            Input::Text(_) => {
                out.set_prec(precision);
                let lo_round = assign_endpoint(self, out.lo_mut(), precision, Round::Down)?;
                let hi_round = assign_endpoint(self, out.hi_mut(), precision, Round::Up)?;
                out.set_immovable(lo_round == Ordering::Equal, hi_round == Ordering::Equal);
                out.set_error_flags(if out.lo().is_nan()
                    || out.hi().is_nan()
                    || (out.lo() == out.hi() && out.lo().is_infinite())
                {
                    ErrorFlags::error()
                } else {
                    ErrorFlags::none()
                });
                Ok(())
            }
            Input::Range(value) => value.assign_to_ival(precision, out),
        }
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

    pub(crate) fn to_ival(&self, precision: u32) -> Result<Ival, ParseIvalError> {
        let mut interval = Ival::zero(precision);
        self.assign_to_ival(precision, &mut interval)?;
        Ok(interval)
    }

    fn assign_to_ival(&self, precision: u32, out: &mut Ival) -> Result<(), ParseIvalError> {
        if self.lower.is_range() || self.upper.is_range() {
            return Err(ParseIvalError);
        }

        out.set_prec(precision);
        let lower_round = assign_endpoint(&self.lower, out.lo_mut(), precision, Round::Down)?;
        let upper_round = assign_endpoint(&self.upper, out.hi_mut(), precision, Round::Up)?;
        if out.lo() > out.hi() {
            return Err(ParseIvalError);
        }
        // A non-singleton input range has intentional width. Its exact bounds
        // must not make that width look like a precision-stuck result.
        let singleton = out.lo() == out.hi()
            && lower_round == Ordering::Equal
            && upper_round == Ordering::Equal;
        out.set_immovable(singleton, singleton);
        // Infinite endpoints are valid bounds when they face outwards.
        let lower_is_neg_infinity = out.lo().is_infinite() && out.lo().is_sign_negative();
        let upper_is_pos_infinity = out.hi().is_infinite() && out.hi().is_sign_positive();
        let lower_invalid = is_invalid_endpoint(out.lo()) && !lower_is_neg_infinity;
        let upper_invalid = is_invalid_endpoint(out.hi()) && !upper_is_pos_infinity;
        out.set_error_flags(ErrorFlags::new(false, lower_invalid || upper_invalid));
        Ok(())
    }
}

impl IntoIval for &Input {
    fn into_ival(self, precision: u32) -> Result<Ival, ParseIvalError> {
        match self {
            Input::Bool(value) => Ival::from_value(precision, value),
            Input::F64(value) => Ival::from_value(precision, value),
            Input::Float(value) => Ival::from_value(precision, value),
            Input::Integer(value) => Ival::from_value(precision, value),
            Input::Rational(value) => Ival::from_value(precision, value),
            Input::Text(value) => Ival::from_value(precision, value),
            Input::Range(value) => value.to_ival(precision),
        }
    }
}

impl IntoIval for Input {
    fn into_ival(self, precision: u32) -> Result<Ival, ParseIvalError> {
        (&self).into_ival(precision)
    }
}

fn assign_endpoint(
    input: &Input,
    out: &mut Float,
    precision: u32,
    round: Round,
) -> Result<Ordering, ParseIvalError> {
    out.set_prec(precision);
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

fn is_invalid_endpoint(value: &Float) -> bool {
    value.is_nan() || value.is_infinite()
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
        for value in [f64::from_bits(1), 1.0 + f64::EPSILON, f64::INFINITY, f64::NAN] {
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
}
