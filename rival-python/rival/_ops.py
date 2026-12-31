"""Python expression operations and their codes in rival-ffi/src/expr.rs."""

from __future__ import annotations

from dataclasses import dataclass
from typing import Callable, Optional

from . import _ffi as ffi


@dataclass(frozen=True)
class Op:
    native: Callable
    code: int
    # Omit inputs and result for operations with custom Python constructors.
    # A None entry accepts either real or boolean expressions.
    inputs: Optional[tuple[Optional[str], ...]] = None
    result: Optional[str] = None
    method: Optional[str] = None
    infix: Optional[str] = None
    reflected: bool = False


def unary(code, method=None):
    return Op(ffi.expr_unary, code, ("real",), "real", method)


def binary(code, method=None, infix=None):
    return Op(ffi.expr_binary, code, ("real", "real"), "real", method, infix,
              reflected=method is not None)


def comparison(code, method, infix):
    return Op(ffi.expr_binary, code, ("real", "real"), "bool", method, infix)


def boolean_binary(code, method, infix):
    return Op(ffi.expr_binary, code, ("bool", "bool"), "bool", method, infix, reflected=True)


OPS = {
    "neg": unary(0, "__neg__"),
    "abs": unary(1, "__abs__"),
    "sqrt": unary(2),
    "cbrt": unary(3),
    "pow2": unary(4),
    "exp": unary(5),
    "exp2": unary(6),
    "expm1": unary(7),
    "log": unary(8),
    "log2": unary(9),
    "log10": unary(10),
    "log1p": unary(11),
    "logb": unary(12),
    "sin": unary(13),
    "cos": unary(14),
    "tan": unary(15),
    "asin": unary(16),
    "acos": unary(17),
    "atan": unary(18),
    "sinh": unary(19),
    "cosh": unary(20),
    "tanh": unary(21),
    "asinh": unary(22),
    "acosh": unary(23),
    "atanh": unary(24),
    "erf": unary(25),
    "erfc": unary(26),
    "lgamma": unary(27),
    "tgamma": unary(28),
    "rint": unary(29),
    "round": unary(30),
    "ceil": unary(31),
    "floor": unary(32),
    "trunc": unary(33),
    "not_": Op(ffi.expr_unary, 34, ("bool",), "bool", "__invert__"),
    "assert_": Op(ffi.expr_unary, 35, ("bool",), "bool"),
    "error": Op(ffi.expr_unary, 36, (None,), "bool"),

    "cosu": Op(ffi.expr_unary_param, 0),
    "sinu": Op(ffi.expr_unary_param, 1),
    "tanu": Op(ffi.expr_unary_param, 2),

    "add": binary(0, "__add__", "+"),
    "sub": binary(1, "__sub__", "-"),
    "mul": binary(2, "__mul__", "*"),
    "div": binary(3, "__truediv__", "/"),
    "pow": binary(4, "__pow__"),
    "hypot": binary(5),
    "fmin": binary(6),
    "fmax": binary(7),
    "fdim": binary(8),
    "copysign": binary(9),
    "fmod": binary(10),
    "remainder": binary(11),
    "atan2": binary(12),
    "and_": boolean_binary(13, "__and__", "&"),
    "or_": boolean_binary(14, "__or__", "|"),
    "eq": Op(ffi.expr_binary, 15, method="__eq__", infix="=="),
    "ne": Op(ffi.expr_binary, 16, method="__ne__", infix="!="),
    "xor": boolean_binary(16, "__xor__", "^"),  # Boolean inequality.
    "lt": comparison(17, "__lt__", "<"),
    "le": comparison(18, "__le__", "<="),
    "gt": comparison(19, "__gt__", ">"),
    "ge": comparison(20, "__ge__", ">="),

    "fma": Op(ffi.expr_ternary, 0, ("real", "real", "real"), "real"),
    "ite": Op(ffi.expr_ternary, 1),
}
