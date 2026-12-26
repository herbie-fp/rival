"""Immutable, typed symbolic expressions; no implicit Python-value coercion."""

from __future__ import annotations

import math
import re
from dataclasses import dataclass
from decimal import Context, Decimal, InvalidOperation
from fractions import Fraction


@dataclass(frozen=True, eq=False, repr=False)
class Expression:
    _kind: str
    type: str
    _args: tuple = ()
    _value: object = None
    _owner: object = None

    __hash__ = None

    def __bool__(self):
        raise TypeError("Symbolic expressions have no Python truth value; use &, |, ~, "
                        "and condition.ite(then, otherwise), and split chained comparisons")

    def __repr__(self):
        if self._kind in ("var", "literal", "constant"):
            return str(self._value)
        if self._kind == "ite":
            condition, yes, no = self._args
            return f"(if {condition} then {yes} else {no})"
        symbols = {"add": "+", "sub": "-", "mul": "*", "div": "/",
                   "eq": "==", "ne": "!=", "lt": "<", "le": "<=", "gt": ">",
                   "ge": ">=", "and_": "&", "or_": "|", "xor": "^"}
        if self._kind in symbols:
            return f"({self._args[0]} {symbols[self._kind]} {self._args[1]})"
        return f"{self._kind}({', '.join(map(str, self._args))})"

    def ite(self, then, otherwise):
        return ite(self, then, otherwise)

    def __pos__(self):
        _require(self, "real")
        return self

    def __round__(self, ndigits=None):
        if ndigits is not None:
            raise TypeError("Symbolic round() does not support ndigits")
        return round(self)

def _require(value, expected=None):
    if not isinstance(value, Expression):
        raise TypeError("Expected a Rival expression; wrap Python values in real_lit() or bool_lit()")
    if expected is not None and value.type != expected:
        raise TypeError(f"Expected {expected} expression, got {value.type}")
    return value


def _node(kind, result_type, args):
    owner = None
    for arg in args:
        _require(arg)
        if arg._owner is not None:
            if owner is not None and owner is not arg._owner:
                raise ValueError("Expressions belong to different machines")
            owner = arg._owner
    return Expression(kind, result_type, tuple(args), _owner=owner)


def real_lit(value):
    """Construct an exact real literal. Floats retain their existing binary value."""
    if isinstance(value, bool) or not isinstance(value, (int, float, str, Fraction, Decimal)):
        raise TypeError("real_lit() expects int, float, str, Fraction, or Decimal, not bool")
    if isinstance(value, str):
        value = value.strip()
        # Decimal silently strips underscores even when they split a sign or exponent.
        if not value or "\0" in value or re.search(r"(?<!\d)_|_(?!\d)", value):
            raise ValueError("Invalid real literal")
    # Preserve supplied text for readable diagnostics, including scientific notation.
    if isinstance(value, int):
        display = str(Decimal(value))
    elif isinstance(value, Fraction):
        display = f"{Decimal(value.numerator)}/{Decimal(value.denominator)}"
    else:
        display = str(value)
    if isinstance(value, str):
        try:
            if "/" in value:
                numerator, denominator = value.split("/", 1)
                divisor = int(denominator)
                value = Fraction(int(numerator), divisor)
                # Fraction validates the divisor but discards the sign of zero.
                if not value and numerator.startswith("-") != (divisor < 0):
                    value = -0.0
            else:
                value = Decimal(value, context=Context(traps=[InvalidOperation]))
        except (InvalidOperation, ValueError, ZeroDivisionError) as exc:
            raise ValueError(f"Invalid real literal: {display!r}") from exc

    if isinstance(value, float) and not math.isfinite(value):
        value = Decimal.from_float(value)
    if isinstance(value, Decimal):
        if value.is_nan():
            # Check the spelling because Decimal normalizes "NaN0" to "NaN".
            if display.lstrip("+-").lower() != "nan":
                raise ValueError(f"Invalid real literal: {display!r}")
            return NAN
        if value.is_infinite():
            return -INF if value.is_signed() else INF
        value = float(value) if value.is_zero() else Fraction(value)
    return Expression("literal", "real", _args=(value,), _value=display)


def bool_lit(value):
    if not isinstance(value, bool):
        raise TypeError("bool_lit() expects True or False")
    return Expression("literal", "bool", _value=value)


def ite(condition, then, otherwise):
    _require(condition, "bool")
    _require(then)
    _require(otherwise, then.type)
    return _node("ite", then.type, (condition, then, otherwise))


# Function names and their logical signatures. Native operation mapping lives in
# _rival, so constructing an expression does not allocate native resources.
_REAL_UNARY = (
    "neg abs sqrt cbrt pow2 exp exp2 expm1 log log2 log10 log1p logb "
    "sin cos tan asin acos atan sinh cosh tanh asinh acosh atanh erf erfc "
    "lgamma tgamma rint round ceil floor trunc"
).split()
_REAL_BINARY = "add sub mul div pow hypot fmin fmax fdim copysign fmod remainder atan2".split()
_SIGNATURES = {name: (("real",), "real") for name in _REAL_UNARY}
_SIGNATURES.update({name: (("real", "real"), "real") for name in _REAL_BINARY})
_SIGNATURES.update({name: (("real", "real"), "bool") for name in ("lt", "le", "gt", "ge")})
_SIGNATURES.update({name: (("bool", "bool"), "bool") for name in ("and_", "or_", "xor")})
_SIGNATURES.update(not_=(("bool",), "bool"), error=(("real",), "bool"),
                   fma=(("real", "real", "real"), "real"))


def _function(name, signature):
    types, result = signature

    def operation(*args):
        if len(args) != len(types):
            raise TypeError(f"{name}() expects {len(types)} argument(s), got {len(args)}")
        for arg, expected in zip(args, types):
            _require(arg, expected)
        return _node(name, result, args)

    operation.__name__ = name
    operation.__doc__ = f"Construct a symbolic {name} expression ({', '.join(types)}) -> {result}."
    return operation


for _name, _signature in _SIGNATURES.items():
    globals()[_name] = _function(_name, _signature)


def floordiv(left, right):
    """Construct floor(left / right) using exact real arithmetic."""
    return floor(div(left, right))


def mod(left, right):
    """Construct left - right * floor(left / right), with the divisor's sign."""
    return sub(left, mul(right, floordiv(left, right)))


def eq(left, right):
    _require(left)
    _require(right, left.type)
    return _node("eq", "bool", (left, right))


def ne(left, right):
    _require(left)
    _require(right, left.type)
    return _node("ne", "bool", (left, right))


for _dunder, _name in {
    "add": "add", "sub": "sub", "mul": "mul", "truediv": "div",
    "pow": "pow", "abs": "abs",
    "floordiv": "floordiv", "mod": "mod", "iadd": "add",
    "neg": "neg", "invert": "not_", "and": "and_", "or": "or_", "xor": "xor",
    "eq": "eq", "ne": "ne", "lt": "lt", "le": "le", "gt": "gt", "ge": "ge",
}.items():
    setattr(Expression, f"__{_dunder}__", globals()[_name])


def _reverse(name):
    def operation(self, other):
        return globals()[name](other, self)
    return operation


for _dunder, _name in {"add": "add", "sub": "sub", "mul": "mul", "truediv": "div",
                       "floordiv": "floordiv", "mod": "mod",
                       "pow": "pow", "and": "and_", "or": "or_", "xor": "xor"}.items():
    setattr(Expression, f"__r{_dunder}__", _reverse(_name))

PI = Expression("constant", "real", _value="PI")
E = Expression("constant", "real", _value="E")
INF = Expression("constant", "real", _value="INF")
NAN = Expression("constant", "real", _value="NAN")
__all__ = ["Expression", "real_lit", "bool_lit", "ite", "eq", "ne", "floordiv", "mod",
           "PI", "E", "INF", "NAN", *_SIGNATURES]
