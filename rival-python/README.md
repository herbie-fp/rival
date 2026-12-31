# Rival for Python

Build typed symbolic expressions and evaluate them with correctly rounded outputs:

```python
import rival as r

with r.machine() as m:
    x = m.real_var("x")
    y = m.bool_var("y")

    m.add(
        y.ite(x + r.real_lit("1e400"), r.real_lit(1)),
        dtype=r.float64,
    )
    m.add(r.ceil(r.sin(x)), dtype=r.float64)

    print(m)
    assert m.apply(2, True) == (float("inf"), 1.0)
    assert m.apply(2, False) == (1.0, 1.0)
```

For a larger example, [projectile.py](examples/projectile.py) builds a
projectile-height model. It combines `r.PI`, exact decimal literals, overloaded
arithmetic, `r.sin`, a boolean comparison, `.ite()`, and several output dtypes.
Inputs are supplied positionally in the order `speed`, then `time`.

## Native library selection

Set `RIVAL_LIBRARY` to the path of a native Rival library before importing
`rival` to select a specific build. An invalid override raises `ABIError`.
If unset or empty, Rival looks for the packaged library first, then local
release and debug builds, in that order.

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
`m.dtypes` returns the output types in the order they were added.
`r.float64` rounds to the nearest binary64 value, breaking ties to even.

Use a context manager as above or call `m.close()` to release native resources.
Machines cannot be copied. Closing is idempotent and permanent. `print(m)` displays
the variables, symbolic outputs and dtypes.

`r.machine(max_precision=10000, profile_capacity=10000)` accepts compilation
settings. Profiling is controlled by `m.profiling_enabled`, inspected with
`m.profiling_info`, and cleared with `m.reset_profiling()`.
Recompilation preserves the enabled setting but clears native profiling history.

## Expressions and explicit literals

Use variables, literals, and operations to create expressions. Use
`r.Expression` for type annotations and `isinstance()` checks. Direct
construction raises `TypeError`. Expressions are immutable, so both
`copy.copy()` and `copy.deepcopy()` return the original expression.

Rival checks types and machine ownership as expressions are built.
Mixing variables from different machines is an error. Constant-only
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

See [Numeric strings](#numeric-strings) for the syntax shared by
`real_lit()` and `apply()`.

`bool_lit` accepts only `True` or `False`, not integers.
The constants `r.PI`, `r.E`, `r.INF`, and `r.NAN` are expressions.

Supported Python operators and functions:

| Python syntax | Symbolic operation |
| --- | --- |
| `+x`, `-x`, `x + y`, `x - y`, `x * y`, `x / y` | Real arithmetic |
| `x += y` | Rebind `x` to a new addition expression; no mutation |
| `x ** y`, `pow(x, y)` | Real power |
| `abs(x)` | Absolute value |
| `r.floor(x)`, `r.ceil(x)`, `r.trunc(x)` | Symbolic integer-valued real operations |
| `x < y`, `x <= y`, `x > y`, `x >= y` | Real comparisons |
| `x == y`, `x != y` | Equality of expressions with matching logical types |
| `a & b`, `a \| b`, `a ^ b`, `~a` | Boolean operations |

These functions return expressions, not Python numbers. Use `r.sin(x)` and
other Rival functions for operations that Python does not dispatch to expressions.
Absolute value uses `r.abs(x)` or Python's `abs(x)`; `r.fabs(x)` is unsupported.
Use `r.round(x)` for integer rounding with ties to even. Python's built-in
`round(x)` raises `TypeError` for symbolic expressions.
For power, use `r.pow(x, y)`, `x ** y`, or Python's built-in `pow(x, y)`.
Both operands must be real expressions; the three-argument modular form is unsupported.
Python's `math` functions are not symbolic; use `r.sin(x)`, `r.floor(x)`,
`r.ceil(x)`, and `r.trunc(x)`.

Use `r.fmod(x, y)` for the remainder after truncating the quotient toward zero.
Use `r.remainder(x, y)` for the remainder after rounding the quotient to the
nearest integer, with ties to even.

Expressions stay immutable when using `+=`. Aliases and already registered
outputs keep their original expressions.

```python
with r.machine() as m:
    x = m.real_var("x")
    m.add(x, dtype=r.float64)
    x += r.real_lit(3)
    m.add(r.round(x), dtype=r.float64)
    m.add(r.fmod(x, r.real_lit(2)), dtype=r.float64)
    m.add(r.remainder(x, r.real_lit(2)), dtype=r.float64)
    assert m.apply(-10) == (-10.0, -7.0, -1.0, 1.0)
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
`pow`, `hypot`, `fmin`, `fmax`, `fdim`, `copysign`, `fmod`, `remainder`, `atan2`,
`fma`, and `error`. Boolean operations are also available as `r.and_`,
`r.or_`, `r.not_`, and `r.xor`.

`r.error(expr)` accepts real and boolean expressions. For example,
`r.error(r.assert_(b))` returns true when the boolean condition `b` is false.

Use `r.sinu(u, x)`, `r.cosu(u, x)`, or `r.tanu(u, x)` for angles measured
in `u` units per turn. Pass a Python integer from 1 through `2**32 - 1` for
`u` and a real expression for `x`. For example, `r.sinu(360, x)` takes degrees.

`r.assert_(condition)` creates a Boolean expression. When evaluated as an
output, it returns `True` if the condition holds and raises
`r.InvalidInputError` otherwise.

## Numeric strings

`r.real_lit(text)` and `m.apply(text)` use the same numeric grammar for real
values. These Python regular expressions describe the three accepted forms.
Use `fullmatch` to check the entire string.

```python
import re

# Rust accepts Unicode whitespace around the value and on either side of "/".
ws = r"[^\S\x1c-\x1f]*"
decimal = r"[+-]?(?:[0-9]+(?:\.[0-9]*)?|\.[0-9]+)(?:[eE][+-]?[0-9]+)?"
fraction = rf"[+-]?[0-9]+{ws}/{ws}[+-]?0*[1-9][0-9]*"
special = r"[+-]?(?ai:inf(?:inity)?|nan)"
number = re.compile(rf"{ws}(?:{decimal}|{fraction}|{special}){ws}")

assert number.fullmatch(" -.25e+2 ")
assert number.fullmatch("1 / -03")
assert number.fullmatch("+Infinity")
assert not number.fullmatch("1/00")
assert not number.fullmatch("1_000")
```

- **Decimals** include integers, `"5."`, `".5"`, and `"1e-3"`. Only ASCII
  digits are accepted. For nonzero values, Rival drops trailing fractional
  zeros and subtracts the remaining fractional digit count from the exponent
  (default 0). The result must be between −10,000,000 and 10,000,000 inclusive.
  For example, `"1.00e-10000000"` is accepted and `"1.2e-10000000"` is rejected.
  The regex checks syntax only. Near the limit, the power of ten alone
  takes about 4 MiB of memory, plus temporary allocations.
- **Fractions** require two signed or unsigned integers and a nonzero
  denominator. Both `"-0/1"` and `"0/-1"` give `-0.0`, while `"-0/-1"` gives
  `+0.0`.
- **Special values** accept an optional sign and any ASCII capitalization
  of `inf`, `infinity`, or `nan`. NaN payloads and signaling NaNs are rejected.
  Parsing and evaluation are separate. An infinite literal can be returned
  directly, while an infinite runtime input is invalid. A direct NaN result
  raises `InvalidInputError`.

Malformed numeric text raises `ValueError` when `m.add()` compiles a literal
and `MisuseError` when the evaluator loads a runtime input. Unused numeric
text is not parsed. Python rejects embedded NULs immediately.

## Runtime inputs

The explicit-literal rule applies only to expression construction.
Real inputs to `apply` accept Python `int`, `float`, `fractions.Fraction`,
and [numeric strings](#numeric-strings). Python booleans and the strings `"true"` and `"false"`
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
