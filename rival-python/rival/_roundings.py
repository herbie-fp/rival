"""Public rounding-mode objects for configured numeric output types."""

from enum import Enum


class Rounding(Enum):
    """A direction used when converting an output to a numeric dtype."""

    nearest = 0
    up = 1
    down = 2
    toward_zero = 3
    away_zero = 4

    def __repr__(self):
        return f"r.{self.name}"


nearest = Rounding.nearest
up = Rounding.up
down = Rounding.down
toward_zero = Rounding.toward_zero
away_zero = Rounding.away_zero


__all__ = [
    "Rounding", "nearest", "up", "down", "toward_zero", "away_zero",
]
