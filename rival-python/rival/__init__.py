"""Python bindings for the Rival f64 evaluator."""

from ._ffi import (
    ABIError,
    InvalidInputError,
    MisuseError,
    RivalError,
    UnsamplableError,
)
from ._machine import Machine, _DType, machine
from ._expressions import *
from ._expressions import __all__ as _expression_exports

float64 = _DType.float64
bool = _DType.bool

__all__ = [
    "ABIError", "InvalidInputError", "Machine", "MisuseError", "RivalError",
    "UnsamplableError", "machine", "float64", "bool", *_expression_exports,
]
