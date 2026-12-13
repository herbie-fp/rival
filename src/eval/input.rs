//! Original runtime values retained while input instructions are reevaluated.

use rug::{Assign, Float, Integer, Rational};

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

    pub(crate) fn assign_to(&self, precision: u32, out: &mut Ival) -> Result<(), ParseIvalError> {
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
            Input::Text(_) | Input::Range(_) => {
                out.clone_from(&Ival::with_val(precision, self)?);
                Ok(())
            }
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
        if self.lower.is_range() || self.upper.is_range() {
            return Err(ParseIvalError);
        }
        let lower = Ival::with_val(precision, &self.lower)?;
        let upper = Ival::with_val(precision, &self.upper)?;
        if lower.lo() > upper.hi() {
            return Err(ParseIvalError);
        }
        let mut interval = Ival::from_lo_hi(lower.lo().clone(), upper.hi().clone());
        // A non-singleton input range has intentional width. Its exact bounds
        // must not make that width look like a precision-stuck result.
        let singleton = lower.lo() == upper.hi() && lower.lo_immovable() && upper.hi_immovable();
        interval.set_immovable(singleton, singleton);
        let lower_err = lower.error_flags();
        let upper_err = upper.error_flags();
        // Infinite endpoints are valid bounds when they face outwards.
        let lower_is_neg_infinity = lower.lo().is_infinite() && lower.lo().is_sign_negative();
        let upper_is_pos_infinity = upper.hi().is_infinite() && upper.hi().is_sign_positive();
        let lower_invalid = lower_err.total() && !lower_is_neg_infinity;
        let upper_invalid = upper_err.total() && !upper_is_pos_infinity;
        interval.set_error_flags(ErrorFlags::new(
            (lower_err.partial() && !lower_is_neg_infinity)
                || (upper_err.partial() && !upper_is_pos_infinity),
            lower_invalid || upper_invalid,
        ));
        Ok(interval)
    }
}

impl IntoIval for &Input {
    fn into_ival(self, precision: u32) -> Result<Ival, ParseIvalError> {
        match self {
            Input::Bool(value) => Ival::with_val(precision, value),
            Input::F64(value) => Ival::with_val(precision, value),
            Input::Float(value) => Ival::with_val(precision, value),
            Input::Integer(value) => Ival::with_val(precision, value),
            Input::Rational(value) => Ival::with_val(precision, value),
            Input::Text(value) => Ival::with_val(precision, value),
            Input::Range(value) => value.to_ival(precision),
        }
    }
}

impl IntoIval for Input {
    fn into_ival(self, precision: u32) -> Result<Ival, ParseIvalError> {
        (&self).into_ival(precision)
    }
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
            input.assign_to(requested, &mut out).unwrap();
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
            input.assign_to(2, &mut out).unwrap();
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
            input.assign_to(60, &mut out).unwrap();
            assert_eq!(out.prec(), 2);
            assert_eq!(out.lo(), &Float::with_val(2, value));
            assert_eq!(out.hi(), &Float::with_val(2, value));
            assert!(out.lo_immovable() && out.hi_immovable());
        }
    }
}
