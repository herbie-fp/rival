"""Immutable, typed symbolic expressions; no implicit Python-value coercion."""

from __future__ import annotations

import math
from dataclasses import dataclass
from decimal import Decimal
from fractions import Fraction


def _integer_text(value: int) -> str:
    # Decimal formats huge integers without Python's int-to-string digit limit.
    return str(Decimal(value))


def _fraction_text(value: Fraction) -> str:
    return f"{_integer_text(value.numerator)}/{_integer_text(value.denominator)}"


@dataclass(init=False, frozen=True, eq=False, repr=False)
class Expression:
    """An immutable symbolic value created by Rival operations and machines."""

    _kind: str
    type: str
    _args: tuple
    _value: object
    _owner: object

    __hash__ = None

    def __init__(self, *args, **kwargs):
        raise TypeError("Use Rival literals, variables, or operations to create expressions")

    def __copy__(self):
        return self

    def __deepcopy__(self, memo):
        return self

    def __bool__(self):
        raise TypeError("Symbolic expressions have no Python truth value; use &, |, ~, "
                        "and condition.ite(then, otherwise), and split chained comparisons")

    def __repr__(self):
        if self._kind == "literal" and self.type == "real":
            if isinstance(self._value, int):
                return _integer_text(self._value)
            if isinstance(self._value, Fraction):
                return _fraction_text(self._value)
        if self._kind in ("var", "literal", "constant"):
            return str(self._value)
        if self._kind in ("sinu", "cosu", "tanu"):
            return f"{self._kind}({self._value}, {self._args[0]})"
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


def _expression(kind, result_type, args=(), *, value=None, owner=None) -> Expression:
    """Initialize frozen fields only on a fresh expression."""
    expr = object.__new__(Expression)
    object.__setattr__(expr, "_kind", kind)
    object.__setattr__(expr, "type", result_type)
    object.__setattr__(expr, "_args", args)
    object.__setattr__(expr, "_value", value)
    object.__setattr__(expr, "_owner", owner)
    return expr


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
    return _expression(kind, result_type, tuple(args), owner=owner)


def real_lit(value):
    """Construct an exact real literal. Floats retain their existing binary value."""
    if isinstance(value, bool) or not isinstance(value, (int, float, str, Fraction)):
        raise TypeError("real_lit() expects int, float, str, or Fraction, not bool")
    if isinstance(value, str) and "\0" in value:
        raise ValueError("Literal contains an embedded NUL character")
    if isinstance(value, float) and not math.isfinite(value):
        if math.isnan(value):
            return NAN
        return -INF if value < 0 else INF
    return _expression("literal", "real", value=value)


def bool_lit(value):
    if not isinstance(value, bool):
        raise TypeError("bool_lit() expects True or False")
    return _expression("literal", "bool", value=value)


def ite(condition, then, otherwise):
    _require(condition, "bool")
    _require(then)
    _require(otherwise, then.type)
    return _node("ite", then.type, (condition, then, otherwise))


# Function names and their logical signatures. Native operation mapping lives in
# _ffi, so constructing an expression does not allocate native resources.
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
                   assert_=(("bool",), "bool"), fma=(("real", "real", "real"), "real"))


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


def _trig_units(name, u, x):
    if isinstance(u, bool) or not isinstance(u, int):
        raise TypeError("Units per turn must be an integer")
    if not 1 <= u <= 2**32 - 1:
        raise ValueError("Units per turn must be between 1 and 2**32 - 1")
    _require(x, "real")
    return _expression(name, "real", (x,), value=u, owner=x._owner)


def sinu(u, x):
    """Sine of x in units of 1/u turns."""
    return _trig_units("sinu", u, x)


def cosu(u, x):
    """Cosine of x in units of 1/u turns."""
    return _trig_units("cosu", u, x)


def tanu(u, x):
    """Tangent of x in units of 1/u turns."""
    return _trig_units("tanu", u, x)


def eq(left, right):
    _require(left)
    _require(right, left.type)
    return _node("eq", "bool", (left, right))


def ne(left, right):
    _require(left)
    _require(right, left.type)
    return _node("ne", "bool", (left, right))


def _reverse(operation):
    def reflected(self, other):
        return operation(other, self)
    return reflected


Expression.__add__ = add
Expression.__sub__ = sub
Expression.__mul__ = mul
Expression.__truediv__ = div
Expression.__pow__ = pow
Expression.__abs__ = abs
Expression.__neg__ = neg

Expression.__invert__ = not_
Expression.__and__ = and_
Expression.__or__ = or_
Expression.__xor__ = xor

Expression.__eq__ = eq
Expression.__ne__ = ne
Expression.__lt__ = lt
Expression.__le__ = le
Expression.__gt__ = gt
Expression.__ge__ = ge

Expression.__radd__ = _reverse(add)
Expression.__rsub__ = _reverse(sub)
Expression.__rmul__ = _reverse(mul)
Expression.__rtruediv__ = _reverse(div)
Expression.__rpow__ = _reverse(pow)
Expression.__rand__ = _reverse(and_)
Expression.__ror__ = _reverse(or_)
Expression.__rxor__ = _reverse(xor)

PI = _expression("constant", "real", value="PI")
E = _expression("constant", "real", value="E")
INF = _expression("constant", "real", value="INF")
NAN = _expression("constant", "real", value="NAN")
__all__ = ["Expression", "real_lit", "bool_lit", "ite", "eq", "ne",
           "sinu", "cosu", "tanu", "PI", "E", "INF", "NAN", *_SIGNATURES]
