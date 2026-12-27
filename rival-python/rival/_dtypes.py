"""Output types supported by the Python bindings."""

from enum import Enum


class _DType(Enum):
    # Values match RivalDiscType in the C API.
    bool = 0
    float64 = 2

    def __repr__(self):
        return f"r.{self.name}"


float64 = _DType.float64
bool = _DType.bool

__all__ = ["float64", "bool"]
