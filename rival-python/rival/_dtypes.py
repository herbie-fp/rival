"""Immutable output types with optional rounding configuration."""

from dataclasses import dataclass
from typing import Optional

from ._roundings import Rounding, nearest


_UNSET = object()


@dataclass(frozen=True, repr=False)
class _DType:
    name: str
    rnd: Optional[Rounding] = None

    def __post_init__(self):
        if self.name not in ("float64", "bool"):
            raise ValueError("Unknown output dtype")
        if self.name == "bool":
            if self.rnd is not None:
                raise ValueError("Boolean outputs do not support rounding")
        elif not isinstance(self.rnd, Rounding):
            raise TypeError("rnd must be a rounding object such as r.nearest or r.up")

    def __call__(self, *, rnd=_UNSET):
        if rnd is _UNSET:
            return self
        if self.name == "bool":
            raise ValueError("Boolean outputs do not support rounding")
        return _DType(self.name, rnd)

    def __repr__(self):
        if self.rnd in (None, nearest):
            return f"r.{self.name}"
        return f"r.{self.name}(rnd={self.rnd!r})"


float64 = _DType("float64", nearest)
bool = _DType("bool")

__all__ = ["float64", "bool"]
