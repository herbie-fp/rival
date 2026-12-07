//! Bindings to FLINT's `arf` floats, for the functions Rival uses.
//!
//! The build script compiles the FLINT sources in `flint` and links them
//! statically, against the GMP and MPFR that `gmp-mpfr-sys` builds.
#![allow(non_camel_case_types)]

use std::ffi::c_int;

use gmp_mpfr_sys::gmp::limb_t;
use gmp_mpfr_sys::mpfr::{mpfr_t, rnd_t};

/// FLINT's signed word, as wide as a limb.
pub type slong = isize;

/// An arbitrary-precision float with an unbounded exponent.
#[repr(C)]
pub struct arf_struct {
    exp: slong,
    size: slong,
    mantissa: [limb_t; 2],
}

pub type arf_rnd_t = c_int;

/// Round toward zero.
pub const ARF_RND_DOWN: arf_rnd_t = 0;
/// Round away from zero.
pub const ARF_RND_UP: arf_rnd_t = 1;
/// Round toward negative infinity.
pub const ARF_RND_FLOOR: arf_rnd_t = 2;
/// Round toward positive infinity.
pub const ARF_RND_CEIL: arf_rnd_t = 3;
/// Round to nearest, ties to even.
pub const ARF_RND_NEAR: arf_rnd_t = 4;

unsafe extern "C" {
    pub fn arf_init(x: *mut arf_struct);
    pub fn arf_clear(x: *mut arf_struct);
    pub fn arf_is_special(x: *const arf_struct) -> c_int;
    pub fn arf_is_nan(x: *const arf_struct) -> c_int;
    pub fn arf_sgn(x: *const arf_struct) -> c_int;
    pub fn arf_mul_2exp_si(y: *mut arf_struct, x: *const arf_struct, e: slong);
    pub fn arf_set_mpfr(x: *mut arf_struct, y: *const mpfr_t);
    pub fn arf_get_mpfr(y: *mut mpfr_t, x: *const arf_struct, rnd: rnd_t) -> c_int;
}

// These round correctly, and return whether the result is inexact.
macro_rules! unary {
    ($($name:ident)*) => {
        unsafe extern "C" {
            $(pub fn $name(
                res: *mut arf_struct,
                x: *const arf_struct,
                prec: slong,
                rnd: arf_rnd_t,
            ) -> c_int;)*
        }
    };
}

macro_rules! binary {
    ($($name:ident)*) => {
        unsafe extern "C" {
            $(pub fn $name(
                res: *mut arf_struct,
                x: *const arf_struct,
                y: *const arf_struct,
                prec: slong,
                rnd: arf_rnd_t,
            ) -> c_int;)*
        }
    };
}

unary!(arf_exp arf_exp2 arf_expm1 arf_log arf_log2 arf_log10 arf_log1p);
unary!(arf_sin arf_cos arf_tan arf_asin arf_acos arf_atan);
unary!(arf_sinh arf_cosh arf_tanh arf_asinh arf_acosh arf_atanh);
unary!(arf_sin_pi arf_cos_pi arf_tan_pi);
binary!(arf_pow arf_atan2);
