//! Wrappers around MPFR functions using the `rug` and `gmp_mpfr_sys` crates.
//! Uses unsafe functions for ease of implementation.
//!
//! With the `arf` feature, FLINT's arf computes most transcendental functions.
use std::cell::RefCell;
use std::collections::HashMap;
use std::ffi::c_ulong;

use gmp_mpfr_sys::mpfr;
use rug::Float;
use rug::float::Round;

pub(crate) fn to_mpfr_round(rnd: Round) -> mpfr::rnd_t {
    match rnd {
        Round::Down => mpfr::rnd_t::RNDD,
        Round::Up => mpfr::rnd_t::RNDU,
        Round::Zero => mpfr::rnd_t::RNDZ,
        Round::Nearest => mpfr::rnd_t::RNDN,
        _ => mpfr::rnd_t::RNDN,
    }
}

macro_rules! mpfr_unary_op {
    ($name:ident, $func:path $(, $arf:ident)?) => {
        pub fn $name(input: &Float, out: &mut Float, rnd: Round) -> bool {
            $(
                #[cfg(feature = "arf")]
                if let Some(exact) = crate::arf::$arf(input, out, rnd) {
                    return exact;
                }
            )?
            unsafe { $func(out.as_raw_mut(), input.as_raw(), to_mpfr_round(rnd)) == 0 }
        }
    };
}

macro_rules! mpfr_binary_op {
    ($name:ident, $func:path $(, $arf:ident)?) => {
        pub fn $name(lhs: &Float, rhs: &Float, out: &mut Float, rnd: Round) -> bool {
            $(
                #[cfg(feature = "arf")]
                if let Some(exact) = crate::arf::$arf(lhs, rhs, out, rnd) {
                    return exact;
                }
            )?
            unsafe {
                $func(
                    out.as_raw_mut(),
                    lhs.as_raw(),
                    rhs.as_raw(),
                    to_mpfr_round(rnd),
                ) == 0
            }
        }
    };
}

macro_rules! mpfr_periodic_op {
    ($name:ident, $func:path, $arf:ident) => {
        pub fn $name(x: &Float, n: u64, out: &mut Float, rnd: Round) -> bool {
            #[cfg(feature = "arf")]
            if let Some(exact) = crate::arf::$arf(x, n, out, rnd) {
                return exact;
            }
            unsafe {
                $func(
                    out.as_raw_mut(),
                    x.as_raw(),
                    n as c_ulong,
                    to_mpfr_round(rnd),
                ) == 0
            }
        }
    };
}

// Mutating operations

// Basic operations
mpfr_unary_op!(mpfr_neg, mpfr::neg);
mpfr_unary_op!(mpfr_abs, mpfr::abs);

// Roots and powers
mpfr_unary_op!(mpfr_sqrt, mpfr::sqrt);
mpfr_unary_op!(mpfr_cbrt, mpfr::cbrt);
mpfr_unary_op!(mpfr_pow2, mpfr::sqr);

// Exponential functions
mpfr_unary_op!(mpfr_exp, mpfr::exp, exp);
mpfr_unary_op!(mpfr_exp2, mpfr::exp2, exp2);
mpfr_unary_op!(mpfr_expm1, mpfr::expm1, expm1);

// Logarithmic functions
mpfr_unary_op!(mpfr_log, mpfr::log, log);
mpfr_unary_op!(mpfr_log2, mpfr::log2, log2);
mpfr_unary_op!(mpfr_log10, mpfr::log10, log10);
mpfr_unary_op!(mpfr_log1p, mpfr::log1p, log1p);

// Trigonometric functions
mpfr_unary_op!(mpfr_sin, mpfr::sin, sin);
mpfr_unary_op!(mpfr_cos, mpfr::cos, cos);
mpfr_unary_op!(mpfr_tan, mpfr::tan, tan);
mpfr_unary_op!(mpfr_asin, mpfr::asin, asin);
mpfr_unary_op!(mpfr_acos, mpfr::acos, acos);
mpfr_unary_op!(mpfr_atan, mpfr::atan, atan);

// Hyperbolic functions
mpfr_unary_op!(mpfr_sinh, mpfr::sinh, sinh);
mpfr_unary_op!(mpfr_cosh, mpfr::cosh, cosh);
mpfr_unary_op!(mpfr_tanh, mpfr::tanh, tanh);
mpfr_unary_op!(mpfr_asinh, mpfr::asinh, asinh);
mpfr_unary_op!(mpfr_acosh, mpfr::acosh, acosh);
mpfr_unary_op!(mpfr_atanh, mpfr::atanh, atanh);

// Error functions
mpfr_unary_op!(mpfr_erf, mpfr::erf);
mpfr_unary_op!(mpfr_erfc, mpfr::erfc);

// Gamma functions
pub fn mpfr_lgamma(input: &Float, out: &mut Float, rnd: Round) -> bool {
    let mut sign = 0;
    unsafe {
        mpfr::lgamma(
            out.as_raw_mut(),
            &mut sign,
            input.as_raw(),
            to_mpfr_round(rnd),
        ) == 0
    }
}

// Rounding functions
mpfr_unary_op!(mpfr_rint, mpfr::rint);

// Binary operations
mpfr_binary_op!(mpfr_add, mpfr::add);
mpfr_binary_op!(mpfr_sub, mpfr::sub);
mpfr_binary_op!(mpfr_mul, mpfr::mul);
mpfr_binary_op!(mpfr_div, mpfr::div);
mpfr_binary_op!(mpfr_min, mpfr::min);
mpfr_binary_op!(mpfr_max, mpfr::max);
mpfr_binary_op!(mpfr_atan2, mpfr::atan2, atan2);
mpfr_binary_op!(mpfr_pow, mpfr::pow, pow);
mpfr_binary_op!(mpfr_hypot, mpfr::hypot);
mpfr_binary_op!(mpfr_fmod, mpfr::fmod);
mpfr_binary_op!(mpfr_remainder, mpfr::remainder);

// Periodic functions
mpfr_periodic_op!(mpfr_cosu, mpfr::cosu, cosu);
mpfr_periodic_op!(mpfr_sinu, mpfr::sinu, sinu);
mpfr_periodic_op!(mpfr_tanu, mpfr::tanu, tanu);

pub fn mpfr_pi(out: &mut Float, rnd: Round) -> bool {
    unsafe { mpfr::const_pi(out.as_raw_mut(), to_mpfr_round(rnd)) == 0 }
}

pub fn mpfr_integer(x: &Float) -> bool {
    unsafe { mpfr::integer_p(x.as_raw()) != 0 }
}

pub fn mpfr_even(x: &Float) -> bool {
    if !mpfr_integer(x) {
        return false;
    }
    let mut half = Float::with_val(x.prec(), x);
    unsafe {
        mpfr::mul_2si(
            half.as_raw_mut(),
            half.as_raw(),
            -1,
            to_mpfr_round(Round::Nearest),
        );
    }
    mpfr_integer(&half)
}

pub fn mpfr_odd(x: &Float) -> bool {
    mpfr_integer(x) && !mpfr_even(x)
}

pub fn mpfr_e(out: &mut Float, rnd: Round) -> bool {
    mpfr_exp(&Float::with_val(out.prec(), 1), out, rnd)
}

pub fn mpfr_get_exp(x: &Float) -> i64 {
    unsafe { mpfr::get_exp(x.as_raw()) as i64 }
}

pub fn mpfr_floor_inplace(x: &mut Float) -> bool {
    unsafe { mpfr::floor(x.as_raw_mut(), x.as_raw()) == 0 }
}

pub fn mpfr_floor(input: &Float, out: &mut Float, _rnd: Round) -> bool {
    unsafe { mpfr::floor(out.as_raw_mut(), input.as_raw()) == 0 }
}

pub fn mpfr_ceil(input: &Float, out: &mut Float, _rnd: Round) -> bool {
    unsafe { mpfr::ceil(out.as_raw_mut(), input.as_raw()) == 0 }
}

pub fn mpfr_round_inplace(x: &mut Float) -> bool {
    unsafe { mpfr::rint(x.as_raw_mut(), x.as_raw(), to_mpfr_round(Round::Nearest)) == 0 }
}

pub fn mpfr_round(input: &Float, out: &mut Float, _rnd: Round) -> bool {
    unsafe {
        mpfr::rint(
            out.as_raw_mut(),
            input.as_raw(),
            to_mpfr_round(Round::Nearest),
        ) == 0
    }
}

pub fn mpfr_trunc(input: &Float, out: &mut Float, _rnd: Round) -> bool {
    unsafe { mpfr::trunc(out.as_raw_mut(), input.as_raw()) == 0 }
}

pub fn mpfr_cmpabs(x: &Float, y: &Float) -> i32 {
    unsafe { mpfr::cmpabs(x.as_raw(), y.as_raw()) }
}

pub fn mpfr_sign(x: &Float) -> i32 {
    unsafe { mpfr::sgn(x.as_raw()) }
}

// Non-mutating functions
// TODO: Consider some kind of caching for these

pub fn zero(prec: u32) -> Float {
    Float::with_val(prec, 0)
}

pub fn inf(prec: u32) -> Float {
    Float::with_val(prec, f64::INFINITY)
}

/// A function that overflows once its input passes a threshold.
#[derive(Clone, Copy, PartialEq, Eq, Hash)]
pub enum Overflow {
    Exp,
    Exp2,
    Sinh,
    Cosh,
}

const MAX_THRESHOLDS: usize = 4096;
thread_local! {
    static THRESHOLDS: RefCell<HashMap<(Overflow, u32), (Float, Float)>> = RefCell::default();
}

/// Call `f` with `-t` and `t`, where `t` is one more than the largest
/// input that `func` maps to a finite float of precision `prec`.
pub fn with_overflow_threshold<R>(
    func: Overflow,
    prec: u32,
    f: impl FnOnce(&Float, &Float) -> R,
) -> R {
    THRESHOLDS.with_borrow_mut(|thresholds| {
        if thresholds.len() == MAX_THRESHOLDS {
            thresholds.clear();
        }
        let (lo, hi) = thresholds.entry((func, prec)).or_insert_with(|| {
            let mut hi = inf(prec);
            hi.next_down();
            match func {
                Overflow::Exp => hi.ln_mut(),
                Overflow::Exp2 => hi.log2_mut(),
                Overflow::Sinh => hi.asinh_mut(),
                Overflow::Cosh => hi.acosh_mut(),
            }
            hi += 1;
            (-hi.clone(), hi)
        });
        f(lo, hi)
    })
}
