# Rival for Python

Build typed symbolic expressions and evaluate them with correctly rounded outputs:

```python
import rival as r

with r.machine() as m:
    x = m.real_var("x")
    y = m.bool_var("y")

    m.add(
        y.ite(x + r.real_lit("1e400"), r.real_lit(1)),
        dtype=r.float64(rnd=r.nearest),
    )
    m.add(r.ceil(r.sin(x)), dtype=r.float64(rnd=r.up))

    print(m)
    assert m.apply(2, True) == (float("inf"), 1.0)
    assert m.apply(2, False) == (1.0, 1.0)
```

For a larger example, [projectile.py](examples/projectile.py) builds a
projectile-height model. It combines `r.PI`, exact decimal literals, overloaded
arithmetic, `r.sin`, a boolean comparison, `.ite()`, and several output dtypes.
Inputs are supplied positionally in the order `speed`, then `time`.

## Machines and outputs

This API replaces the previous string-based `Expr`, `Var`, and `compile` API.

`r.machine()` initially creates only a Python object. The first
`m.add(...)` compiles a native evaluator; every subsequent addition recompiles
all outputs. There is no public compilation step. If an addition fails, the
previous outputs and evaluator remain usable.

`apply(*values)` takes positional inputs in variable declaration order.
Results follow output addition order. Existing result behavior is preserved:
one output returns a scalar; multiple outputs return a tuple. Calling
`apply()` before any outputs have been added raises `RuntimeError`.

Variables require unique Python identifier names, excluding keywords and the
reserved constants `PI`, `E`, `INF`, `NAN`. Their logical types are independent
of input representation and output format. All declared variables need runtime
values, even if unused. Declaring a variable after outputs exist also rebuilds
the evaluator to update its input signature.

Use `m.real_vars("x", "y")` or `m.bool_vars("enabled", "visible")` to declare
several variables at once; each returns a tuple in declaration order.

`add` requires `dtype=r.float64` or `dtype=r.bool`.
`r.float64` defaults to nearest rounding (ties to even). Use `dtype=r.float64(rnd=r.up)`
to configure rounding. Supported modes are `r.nearest`, `r.up`, `r.down`,
`r.toward_zero`, and `r.away_zero`.
Dtypes are immutable and reusable. Boolean outputs do not accept rounding.

Use a context manager as above or call `m.close()` to release native resources.
Closing is idempotent; a closed machine cannot be reused. `print(m)` displays
the variables, symbolic outputs and dtypes (including configured rounding).

`r.machine(max_precision=10000, profile_capacity=10000)` accepts compilation
settings. Profiling is controlled by `m.profiling_enabled`, inspected with
`m.profiling_info`, and cleared with `m.reset_profiling()`.
Recompilation preserves the enabled setting but clears native profiling history.

## Expressions and explicit literals

Expressions are immutable and checked for type and machine ownership as they
are built. Mixing variables from different machines is an error. Constant-only
expressions can be reused in any machine.

Python values are never implicitly converted into expression nodes:

```python
with r.machine() as m:
    x = m.real_var("x")
    expression = x + r.real_lit(1)   # Valid.
    # expression = x + 1            # TypeError.
    m.add(expression, dtype=r.float64)
```

`real_lit` accepts integers, strings, `Fraction`, and floats.
Integers, fractions, and decimal/scientific or fraction strings retain
their exact values. Floats retain their already-rounded binary values:
`r.real_lit("0.1")` is exactly one tenth, while `r.real_lit(0.1)` is not.
`r.real_lit("1e400")` is finite; Python's `1e400` is already infinity.

Rust parses numeric strings for both literals and runtime inputs. Invalid text
raises `ValueError` when `m.add()` compiles a literal and `MisuseError` when
the evaluator loads an input. Unused numeric text is not parsed. Python
rejects embedded NULs immediately.

Use ASCII digits, optional signs, decimal or scientific notation, or integer
fractions. Whitespace is allowed around the number and the fraction bar.
Underscores may separate digits, as in `"1_000.25"`. Both `"-0/1"` and
`"0/-1"` give `-0.0`, while `"-0/-1"` gives `+0.0`. NaN strings accept an
optional sign and any capitalization of `NaN`. Payloads and signaling NaNs
are rejected.

`bool_lit` accepts only `True` or `False`, not integers.
The constants `r.PI`, `r.E`, `r.INF`, and `r.NAN` are expressions.

Supported Python operators and functions:

| Python syntax | Symbolic operation |
| --- | --- |
| `+x`, `-x`, `x + y`, `x - y`, `x * y`, `x / y` | Real arithmetic |
| `x // y` | Floor division: `r.floor(x / y)` |
| `x % y` | Modulo: `x - y * r.floor(x / y)` |
| `x += y` | Rebind `x` to a new addition expression; no mutation |
| `x ** y`, `pow(x, y)` | Real power |
| `abs(x)` | Absolute value |
| `round(x)` | Round to an integer, ties to even; no `ndigits` |
| `r.floor(x)`, `r.ceil(x)`, `r.trunc(x)` | Symbolic integer-valued real operations |
| `x < y`, `x <= y`, `x > y`, `x >= y` | Real comparisons |
| `x == y`, `x != y` | Equality of expressions with matching logical types |
| `a & b`, `a \| b`, `a ^ b`, `~a` | Boolean operations |

These functions return expressions, not Python numbers. Use `r.sin(x)` and
other Rival functions for operations that Python does not dispatch to expressions.
Absolute value uses `r.abs(x)` or Python's `abs(x)`; `r.fabs(x)` is unsupported.
Integer rounding uses `r.round(x)` or Python's `round(x)` (ties to even,
no `ndigits` argument).
For power, use `r.pow(x, y)`, `x ** y`, or Python's built-in `pow(x, y)`.
Both operands must be real expressions; the three-argument modular form is unsupported.
Python's `math` functions are not symbolic; use `r.sin(x)`, `r.floor(x)`,
`r.ceil(x)`, and `r.trunc(x)`.

Floor division and modulo are also available as `r.floordiv(x, y)` and
`r.mod(x, y)`. For finite operands with a nonzero divisor, they use the exact
real identities in the table above, rather than Python's intermediate float
rounding. A nonzero modulo result has the divisor's sign: `-5 % 2` gives `1`,
while `5 % -2` gives `-1`. Division by zero is an evaluation error.
`r.fmod` and `r.remainder` remain separate operations with different semantics.

Expressions stay immutable when using `+=`: aliases and already registered
outputs keep their original expressions. Explicit literals are still required,
including for `//`, `%`, and `+=`:

```python
with r.machine() as m:
    x = m.real_var("x")
    m.add(x, dtype=r.float64)
    x += r.real_lit(3)
    m.add(round(x), dtype=r.float64)
    m.add(x // r.real_lit(2), dtype=r.float64)
    m.add(x % r.real_lit(2), dtype=r.float64)
    assert m.apply(-8) == (-8.0, -5.0, -3.0, 1.0)
```

Python `and`, `or`, `not`, conditional expressions, and chained comparisons
cannot be overloaded. Attempting to use a symbolic expression as a Python truth
value raises `TypeError`. Write:

```python
with r.machine() as m:
    x, y = m.real_var("x"), m.real_var("y")
    condition = (x < y) & (y < r.real_lit(5))
    expression = condition.ite(r.sin(x), r.real_lit(0))
    # Equivalent conditional: r.ite(condition, r.sin(x), r.real_lit(0))
    m.add(expression, dtype=r.float64)
```

Both conditional branches must have the same logical type. Parenthesize
comparisons when combining them with `&` or `|`.

Library functions include `sin`, `cos`, `tan`, `asin`, `acos`, `atan`,
`sinh`, `cosh`, `tanh`, `asinh`, `acosh`, `atanh`, `sqrt`, `cbrt`, `pow2`,
`exp`, `exp2`, `expm1`, `log`, `log2`, `log10`, `log1p`, `logb`,
`erf`, `erfc`, `lgamma`, `tgamma`, `abs`, `rint`, `round`, `ceil`, `floor`, `trunc`,
`pow`, `floordiv`, `mod`, `hypot`, `fmin`, `fmax`, `fdim`, `copysign`, `fmod`, `remainder`, `atan2`,
`fma`, and `error`. Boolean operations are also available as `r.and_`,
`r.or_`, `r.not_`, and `r.xor`.

## Runtime inputs

The explicit-literal rule applies only to expression construction.
Real inputs to `apply` accept Python `int`, `float`, `fractions.Fraction`,
and numeric strings. Python booleans and the strings `"true"` and `"false"`
raise `ValueError` for real inputs, regardless of capitalization or surrounding
whitespace. Boolean inputs require a Python `bool`.

Integers and fractions retain exact values. Small values use native FFI fields;
larger values use exact text without rounding to float. Python floats preserve
their existing binary values.

```python
from fractions import Fraction

with r.machine() as m:
    x = m.real_var("x")
    m.add(x * r.real_lit(3) - r.real_lit(1), dtype=r.float64)
    assert m.apply(Fraction(1, 3)) == 0.0
    assert m.apply("1/3") == 0.0
```

Malformed native input raises a `RivalError` subclass.
