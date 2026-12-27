//! Numeric text shared by expression construction and runtime inputs.
use crate::ParseIvalError;
use rug::{Integer, Rational, ops::Pow};

pub(crate) enum Real {
    Exact(Rational),
    Special(f64),
}

fn unsigned(text: &str) -> &str {
    text.strip_prefix(['+', '-']).unwrap_or(text)
}

fn is_digits(text: &str) -> bool {
    !text.is_empty() && text.bytes().all(|b| b.is_ascii_digit())
}

fn integer(text: &str) -> Result<Integer, ParseIvalError> {
    let text = text.trim();
    if !is_digits(unsigned(text)) {
        return Err(ParseIvalError);
    }
    text.parse().map_err(|_| ParseIvalError)
}

fn zero(negative: bool) -> Real {
    Real::Special(if negative { -0.0 } else { 0.0 })
}

pub(crate) fn parse_real(text: &str) -> Result<Real, ParseIvalError> {
    let text = text.trim();
    // Rug accepts misplaced separators and internal whitespace. Check the
    // spelling here so runtime inputs and literals follow the same grammar.
    if text.contains('_') {
        let bytes = text.as_bytes();
        for (i, _) in text.match_indices('_') {
            if i == 0
                || !bytes[i - 1].is_ascii_digit()
                || !bytes.get(i + 1).is_some_and(u8::is_ascii_digit)
            {
                return Err(ParseIvalError);
            }
        }
        return parse_number(&text.replace('_', ""));
    }
    parse_number(text)
}

fn parse_number(text: &str) -> Result<Real, ParseIvalError> {
    let negative = text.starts_with('-');
    if let Some((n, d)) = text.split_once('/') {
        let n = integer(n)?;
        let d = integer(d)?;
        if d == 0 {
            return Err(ParseIvalError);
        }
        if n == 0 {
            return Ok(zero(negative ^ (d < 0)));
        }
        return Ok(Real::Exact(Rational::from((n, d))));
    }
    let body = unsigned(text);
    if body.eq_ignore_ascii_case("nan") {
        return Ok(Real::Special(f64::NAN));
    }
    if body.eq_ignore_ascii_case("inf") || body.eq_ignore_ascii_case("infinity") {
        return Ok(Real::Special(if negative {
            f64::NEG_INFINITY
        } else {
            f64::INFINITY
        }));
    }

    let (mantissa, exponent) = body.split_once(['e', 'E']).unwrap_or((body, "0"));
    if !is_digits(unsigned(exponent)) {
        return Err(ParseIvalError);
    }
    let (whole, fraction) = mantissa.split_once('.').unwrap_or((mantissa, ""));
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
        return Ok(zero(negative));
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
    if scale == 0 {
        return Ok(Real::Exact(Rational::from(digits)));
    }
    let factor = Integer::from(10).pow(power);
    Ok(Real::Exact(if scale < 0 {
        Rational::from((digits, factor))
    } else {
        Rational::from(digits * factor)
    }))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{ExpressionBuilder, Input};

    #[test]
    fn exact_decimal_and_fraction() {
        for text in ["1_2.50e-2", " .125 ", "125e-3", "-1 / -8"] {
            let Real::Exact(value) = parse_real(text).unwrap() else {
                panic!("{text}")
            };
            assert_eq!(value, Rational::from((1, 8)));
        }
        let Real::Exact(value) = parse_real("-1.23e-2").unwrap() else {
            panic!()
        };
        assert_eq!(value, Rational::from((-123, 10000)));
    }

    #[test]
    fn rejects_malformed_text_on_both_paths() {
        let mut builder = ExpressionBuilder::new(["x"]);
        for text in [
            "", ".", "1__0", "1._0", "1 e2", "2/0", "--2", "1/2/3", "NaN1", "1@3",
        ] {
            assert!(builder.text(text).is_err(), "{text}");
            assert!(Input::parse_text(text).is_err(), "{text}");
        }
    }

    #[test]
    fn large_exponents_remain_exact() {
        let Real::Exact(value) = parse_real("-1e-5000").unwrap() else {
            panic!()
        };
        assert_eq!(value, Rational::from((-1, Integer::from(10).pow(5000))));
        assert!(parse_real("1e4294967296").is_err());
        assert!(parse_real("1e-9223372036854775808").is_err());
    }
}
