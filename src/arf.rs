//! Transcendental functions computed by FLINT's arf, with MPFR's results.
//!
//! arf rounds correctly and reports exactness, as MPFR does. It has one zero
//! and no exponent range, so this module adds MPFR's rules for both. Each
//! function returns whether its result is exact, or `None` to leave the call
//! to MPFR.
use std::f64::consts::LN_2;
use std::ffi::c_int;
use std::mem::MaybeUninit;

use gmp_mpfr_sys::mpfr;
use rival_flint_sys::{
    ARF_RND_CEIL, ARF_RND_DOWN, ARF_RND_FLOOR, ARF_RND_NEAR, arf_acos, arf_acosh, arf_asin,
    arf_asinh, arf_atan, arf_atan2, arf_atanh, arf_clear, arf_cos, arf_cos_pi, arf_cosh, arf_exp,
    arf_exp2, arf_expm1, arf_get_mpfr, arf_init, arf_is_nan, arf_is_special, arf_log, arf_log1p,
    arf_log2, arf_log10, arf_mul_2exp_si, arf_pow, arf_rnd_t, arf_set_mpfr, arf_sgn, arf_sin,
    arf_sin_pi, arf_sinh, arf_struct, arf_tan, arf_tan_pi, arf_tanh, slong,
};
use rug::{Float, float::Round, ops::NegAssign};

use crate::mpfr::{mpfr_get_exp, mpfr_odd, to_mpfr_round};

type Unary = unsafe extern "C" fn(*mut arf_struct, *const arf_struct, slong, arf_rnd_t) -> c_int;

struct Arf(arf_struct);

impl Arf {
    fn new() -> Self {
        let mut value = MaybeUninit::uninit();
        unsafe {
            arf_init(value.as_mut_ptr());
            Arf(value.assume_init())
        }
    }

    fn is_nan(&self) -> bool {
        unsafe { arf_is_nan(&self.0) != 0 }
    }
}

impl From<&Float> for Arf {
    fn from(x: &Float) -> Self {
        let mut value = Arf::new();
        unsafe { arf_set_mpfr(&mut value.0, x.as_raw()) };
        value
    }
}

impl Drop for Arf {
    fn drop(&mut self) {
        unsafe { arf_clear(&mut self.0) }
    }
}

fn to_arf_round(rnd: Round) -> arf_rnd_t {
    match rnd {
        Round::Down => ARF_RND_FLOOR,
        Round::Up => ARF_RND_CEIL,
        Round::Zero => ARF_RND_DOWN,
        _ => ARF_RND_NEAR,
    }
}

// Stores `value`, which arf rounded to `out`'s precision, with MPFR's
// overflow and underflow.
fn store(out: &mut Float, value: &Arf, inexact: bool, rnd: Round) -> bool {
    let raw = out.as_raw_mut();
    let mpfr_rnd = to_mpfr_round(rnd);
    unsafe {
        // MPFR asks which way the value was rounded.
        let direction = match rnd {
            _ if !inexact => 0,
            Round::Down => -1,
            Round::Up => 1,
            Round::Zero => -arf_sgn(&value.0),
            _ => 0,
        };
        let mut ternary = arf_get_mpfr(raw, &value.0, mpfr_rnd);
        if ternary == 0 && mpfr::regular_p(raw) != 0 {
            ternary = mpfr::check_range(raw, direction, mpfr_rnd);
        }
        !inexact && ternary == 0
    }
}

// Sets `out` to what MPFR gives for a result past its exponent range.
fn out_of_range(out: &mut Float, negative: bool, overflow: bool, rnd: Round) -> Option<bool> {
    let sign = if negative { -1 } else { 1 };
    unsafe {
        let exp = if overflow {
            mpfr::get_emax()
        } else {
            mpfr::get_emin() - 3
        };
        mpfr::set_si_2exp(out.as_raw_mut(), sign, exp, to_mpfr_round(rnd));
    }
    Some(false)
}

fn unary(f: Unary, x: &Float, out: &mut Float, rnd: Round) -> Option<bool> {
    let operand = Arf::from(x);
    let mut value = Arf::new();
    let prec = out.prec() as slong;
    let inexact = unsafe { f(&mut value.0, &operand.0, prec, to_arf_round(rnd)) != 0 };
    // Outside a function's domain MPFR gives NaN too. arf also gives up on
    // sines of arguments past 2^65536.
    if value.is_nan() && !x.is_nan() {
        return None;
    }
    let exact = store(out, &value, inexact, rnd);
    // Every function here with f(0) = 0 is odd.
    if out.is_zero() && x.is_zero() {
        out.copysign_mut(x);
    }
    Some(exact)
}

macro_rules! unary {
    ($($name:ident: $f:ident,)*) => {
        $(
            pub(crate) fn $name(x: &Float, out: &mut Float, rnd: Round) -> Option<bool> {
                unary($f, x, out, rnd)
            }
        )*
    };
}

unary!(
    log: arf_log,
    log2: arf_log2,
    log10: arf_log10,
    log1p: arf_log1p,
    sin: arf_sin,
    cos: arf_cos,
    tan: arf_tan,
    asin: arf_asin,
    acos: arf_acos,
    atan: arf_atan,
    asinh: arf_asinh,
    acosh: arf_acosh,
    atanh: arf_atanh,
);

// Whether a function that grows like 2^(|x| / per_bit) is sure to leave
// MPFR's exponent range at `x`. MPFR tests this before it computes. arf has
// no range, and would compute every bit of a result that then overflows.
fn exceeds_range(x: &Float, per_bit: f64) -> bool {
    let widest = unsafe { mpfr::get_emax().max(-mpfr::get_emin()) } as f64;
    x.is_normal() && x.to_f64().abs() > (widest + 4.0) * per_bit
}

pub(crate) fn exp(x: &Float, out: &mut Float, rnd: Round) -> Option<bool> {
    if exceeds_range(x, LN_2) {
        return out_of_range(out, false, x.is_sign_positive(), rnd);
    }
    unary(arf_exp, x, out, rnd)
}

pub(crate) fn exp2(x: &Float, out: &mut Float, rnd: Round) -> Option<bool> {
    if exceeds_range(x, 1.0) {
        return out_of_range(out, false, x.is_sign_positive(), rnd);
    }
    unary(arf_exp2, x, out, rnd)
}

pub(crate) fn sinh(x: &Float, out: &mut Float, rnd: Round) -> Option<bool> {
    if exceeds_range(x, LN_2) {
        return out_of_range(out, x.is_sign_negative(), true, rnd);
    }
    unary(arf_sinh, x, out, rnd)
}

pub(crate) fn cosh(x: &Float, out: &mut Float, rnd: Round) -> Option<bool> {
    if exceeds_range(x, LN_2) {
        return out_of_range(out, false, true, rnd);
    }
    unary(arf_cosh, x, out, rnd)
}

// Where a function levels off, arf gives up at 2^128. The result has
// stopped changing long before 2^64.
fn levelling(f: Unary, x: &Float, out: &mut Float, rnd: Round) -> Option<bool> {
    if x.is_normal() && mpfr_get_exp(x) > 64 {
        let sign = if x.is_sign_negative() { -1 } else { 1 };
        return unary(f, &Float::with_val(1, Float::i_exp(sign, 64)), out, rnd);
    }
    unary(f, x, out, rnd)
}

pub(crate) fn tanh(x: &Float, out: &mut Float, rnd: Round) -> Option<bool> {
    levelling(arf_tanh, x, out, rnd)
}

pub(crate) fn expm1(x: &Float, out: &mut Float, rnd: Round) -> Option<bool> {
    if x.is_sign_positive() && exceeds_range(x, LN_2) {
        return out_of_range(out, false, true, rnd);
    }
    levelling(arf_expm1, x, out, rnd)
}

pub(crate) fn atan2(y: &Float, x: &Float, out: &mut Float, rnd: Round) -> Option<bool> {
    // MPFR gives atan2 of a zero y the sign of that zero, and counts -0 as a
    // negative x. arf has one zero, so y = -0 is computed as -atan2(0, x).
    let negate = y.is_zero() && y.is_sign_negative();
    let rnd = match rnd {
        Round::Down if negate => Round::Up,
        Round::Up if negate => Round::Down,
        rnd => rnd,
    };
    let y_arf = Arf::from(y);
    let x_arf = if y.is_zero() && x.is_zero() && x.is_sign_negative() {
        Arf::from(&Float::with_val(1, -1))
    } else {
        Arf::from(x)
    };
    let mut value = Arf::new();
    let prec = out.prec() as slong;
    let inexact =
        unsafe { arf_atan2(&mut value.0, &y_arf.0, &x_arf.0, prec, to_arf_round(rnd)) != 0 };
    let exact = store(out, &value, inexact, rnd);
    if out.is_zero() {
        out.copysign_mut(y);
    } else if negate {
        out.neg_assign();
    }
    Some(exact)
}

pub(crate) fn pow(x: &Float, y: &Float, out: &mut Float, rnd: Round) -> Option<bool> {
    // A negative base keeps its sign under an odd power.
    let odd = x.is_sign_negative() && mpfr_odd(y);
    let real = x.is_sign_positive() || y.is_integer();
    let grows = y.is_sign_positive() == (x.is_normal() && mpfr_get_exp(x) > 0);
    if real && x.is_normal() && y.is_normal() {
        // |log2|x|| is at least `log_bound`, and |y| at least half its power
        // of two, so their product has more bits than any MPFR exponent.
        let log_bound = (mpfr_get_exp(x) - 1).max(-mpfr_get_exp(x));
        let exp_bits = i64::from(mpfr::exp_t::BITS - unsafe { mpfr::get_emax() }.leading_zeros());
        if log_bound >= 1 && mpfr_get_exp(y) + i64::from(log_bound.ilog2()) > exp_bits + 1 {
            return out_of_range(out, odd, grows, rnd);
        }
    }
    let (x_arf, y_arf) = (Arf::from(x), Arf::from(y));
    let mut value = Arf::new();
    let prec = out.prec() as slong;
    let inexact =
        unsafe { arf_pow(&mut value.0, &x_arf.0, &y_arf.0, prec, to_arf_round(rnd)) != 0 };
    if value.is_nan() && real && !x.is_nan() && !y.is_nan() {
        // arf gives up once y log|x| passes 2^128, far out of MPFR's range.
        if !x.is_normal() || !y.is_normal() {
            return None;
        }
        return out_of_range(out, odd, grows, rnd);
    }
    let exact = store(out, &value, inexact, rnd);
    // arf has one zero: (-0)^3 is -0, (-0)^-3 is -inf and (-inf)^-3 is -0.
    if odd && !out.is_sign_negative() && (x.is_zero() || out.is_zero()) {
        out.neg_assign();
    }
    Some(exact)
}

// arf's periodic functions take a multiple of pi, so this computes
// `f(2x / n)`. The quotient is exact only when `n` is a power of two.
fn periodic(f: Unary, x: &Float, n: u64, out: &mut Float, rnd: Round) -> Option<bool> {
    if !n.is_power_of_two() || !x.is_normal() {
        return None;
    }
    let mut angle = Arf::from(x);
    let mut value = Arf::new();
    let prec = out.prec() as slong;
    let inexact = unsafe {
        arf_mul_2exp_si(&mut angle.0, &angle.0, 1 - n.trailing_zeros() as slong);
        f(&mut value.0, &angle.0, prec, to_arf_round(rnd)) != 0
    };
    // MPFR decides the sign of a zero and the value at a pole.
    if unsafe { arf_is_special(&value.0) } != 0 {
        return None;
    }
    Some(store(out, &value, inexact, rnd))
}

pub(crate) fn sinu(x: &Float, n: u64, out: &mut Float, rnd: Round) -> Option<bool> {
    periodic(arf_sin_pi, x, n, out, rnd)
}

pub(crate) fn cosu(x: &Float, n: u64, out: &mut Float, rnd: Round) -> Option<bool> {
    periodic(arf_cos_pi, x, n, out, rnd)
}

pub(crate) fn tanu(x: &Float, n: u64, out: &mut Float, rnd: Round) -> Option<bool> {
    periodic(arf_tan_pi, x, n, out, rnd)
}
