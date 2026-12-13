"""ctypes interface and symbolic machine compiler for the Rival C ABI."""

from __future__ import annotations

import ctypes as C
import ctypes.util
from enum import IntEnum
import math
import keyword
from dataclasses import dataclass
import os
import platform
from decimal import Decimal
from fractions import Fraction
from pathlib import Path
from threading import Lock
from typing import Mapping, Optional, Sequence

from ._expressions import Expression, _require
from ._dtypes import _DType
from ._roundings import Rounding as _PublicRounding

ABI_VERSION = 4
INVALID_EXPR = 0xFFFFFFFF


class UnaryOp(IntEnum):
    NEG = 0
    FABS = 1
    SQRT = 2
    CBRT = 3
    POW2 = 4
    EXP = 5
    EXP2 = 6
    EXPM1 = 7
    LOG = 8
    LOG2 = 9
    LOG10 = 10
    LOG1P = 11
    LOGB = 12
    SIN = 13
    COS = 14
    TAN = 15
    ASIN = 16
    ACOS = 17
    ATAN = 18
    SINH = 19
    COSH = 20
    TANH = 21
    ASINH = 22
    ACOSH = 23
    ATANH = 24
    ERF = 25
    ERFC = 26
    LGAMMA = 27
    TGAMMA = 28
    RINT = 29
    ROUND = 30
    CEIL = 31
    FLOOR = 32
    TRUNC = 33
    NOT = 34
    ERROR = 36


class BinaryOp(IntEnum):
    ADD = 0
    SUB = 1
    MUL = 2
    DIV = 3
    POW = 4
    HYPOT = 5
    FMIN = 6
    FMAX = 7
    FDIM = 8
    COPYSIGN = 9
    FMOD = 10
    REMAINDER = 11
    ATAN2 = 12
    AND = 13
    OR = 14
    EQ = 15
    NE = 16
    LT = 17
    LE = 18
    GT = 19
    GE = 20


class TernaryOp(IntEnum):
    FMA = 0
    IF = 1


class DiscType(IntEnum):
    BOOL = 0
    F32 = 1
    F64 = 2
    BF70 = 3


class Rounding(IntEnum):
    NEAREST = 0
    UP = 1
    DOWN = 2
    TOWARD_ZERO = 3
    AWAY_ZERO = 4


class OutputPolicy(IntEnum):
    REQUIRE_ALL = 0
    ALLOW_PARTIAL = 1


class RivalError(RuntimeError):
    """Base class for errors returned by the native Rival library."""


class InvalidInputError(RivalError):
    """The expression is invalid for the supplied point."""


class UnsamplableError(RivalError):
    """Rival could not determine a result within the configured limits."""


class MisuseError(RivalError):
    """The native API rejected an invalid call or handle."""


class ABIError(ImportError):
    """The native library is missing or has an incompatible ABI."""


_ERRORS = {-1: InvalidInputError, -2: UnsamplableError, -3: MisuseError}


def _library_path() -> Path:
    system = platform.system()
    machine = platform.machine().lower()
    arch = {"amd64": "x86_64", "aarch64": "aarch64", "arm64": "aarch64"}.get(machine, machine)
    if system == "Windows":
        subdir, filename = f"{arch}-windows", "rival3_ffi.dll"
    elif system == "Darwin":
        subdir, filename = f"{arch}-apple-darwin", "librival3_ffi.dylib"
    else:
        subdir, filename = f"{arch}-unknown-linux-gnu", "librival3_ffi.so"
    packaged = Path(__file__).parent / "private" / "native" / subdir / filename
    if packaged.is_file():
        return packaged
    # Editable installs import directly from the source tree. The setup build
    # compiles the Rust library into the repository's Cargo target directory,
    # rather than copying it into the source package as it does for wheels.
    source_root = Path(__file__).resolve().parents[2]
    for profile in ("release", "debug"):
        built = source_root / "rival3-ffi" / "target" / profile / filename
        if built.is_file():
            return built
    env_path = os.environ.get("RIVAL3_LIBRARY")
    if env_path:
        return Path(env_path)
    raise ABIError(f"Rival native library not found for {system} {arch}; looked for {packaged}")


try:
    _lib = C.CDLL(str(_library_path()))
except OSError as exc:
    raise ABIError(f"Could not load Rival native library: {exc}") from exc


def _fn(name: str, restype, argtypes):
    try:
        fn = getattr(_lib, name)
    except AttributeError as exc:
        raise ABIError(f"Native Rival library is missing required symbol {name}; rebuild rival3-ffi") from exc
    fn.restype = restype
    fn.argtypes = argtypes
    return fn


_voidp = C.c_void_p
_size = C.c_size_t
_u32 = C.c_uint32
_i32 = C.c_int32
_charp = C.c_char_p


class _DiscretizationCode(C.Structure):
    _fields_ = [("format", _u32), ("rounding", _u32)]


class _InputKind(IntEnum):
    TEXT = 0
    F64 = 1
    BOOL = 2
    I64 = 3
    U64 = 4
    MPFR = 5
    RATIONAL = 6


class _RivalRational(C.Structure):
    _fields_ = [("numerator", C.c_int64), ("denominator", C.c_uint64)]


class _InputValue(C.Union):
    _fields_ = [("text", _charp), ("f64_value", C.c_double),
                ("bool_value", C.c_bool), ("i64_value", C.c_int64),
                ("u64_value", C.c_uint64), ("mpfr_value", _voidp),
                ("rational_value", _voidp)]


class _RivalInput(C.Structure):
    _fields_ = [("kind", _u32), ("value", _InputValue)]


class _Execution(C.Structure):
    _fields_ = [("instruction_idx", _i32), ("precision", _u32),
                ("time_ms", C.c_double), ("iteration", _u32)]
_version = _fn("rival_version", _u32, [])

if _version() != ABI_VERSION:
    raise ABIError(f"Rival ABI mismatch: expected {ABI_VERSION}, got {_version()}")

_builder_new = _fn("rival_expr_builder_new", _i32, [C.POINTER(_charp), _size, C.POINTER(_voidp)])
_builder_free = _fn("rival_expr_builder_free", None, [_voidp])
_expr_var = _fn("rival_expr_var", _u32, [_voidp, _charp])
_expr_f64 = _fn("rival_expr_f64", _u32, [_voidp, C.c_double])
_expr_bigint = _fn("rival_expr_bigint", _u32, [_voidp, _charp])
_expr_bigrational = _fn("rival_expr_bigrational", _u32, [_voidp, _charp, _charp])
_expr_pi = _fn("rival_expr_pi", _u32, [_voidp])
_expr_e = _fn("rival_expr_e", _u32, [_voidp])
_expr_inf = _fn("rival_expr_infinity", _u32, [_voidp])
_expr_unary = _fn("rival_expr_unary", _u32, [_voidp, _u32, _u32])
_expr_binary = _fn("rival_expr_binary", _u32, [_voidp, _u32, _u32, _u32])
_expr_ternary = _fn("rival_expr_ternary", _u32, [_voidp, _u32, _u32, _u32, _u32])
_options_new = _fn("rival_machine_options_new", _i32, [C.POINTER(_voidp)])
_options_free = _fn("rival_machine_options_free", None, [_voidp])
_options_max_precision = _fn("rival_machine_options_set_max_precision", _i32, [_voidp, _u32])
_options_profile_capacity = _fn("rival_machine_options_set_profile_capacity", _i32, [_voidp, _size])
_machine_new = _fn("rival_machine_new", _i32, [_voidp, C.POINTER(_u32), C.POINTER(_DiscretizationCode), _size, _voidp, C.POINTER(_voidp)])
_machine_free = _fn("rival_machine_free", None, [_voidp])
# Typed inputs preserve exact Python integers and rational strings.
_apply_any = _fn("rival_machine_apply_any_to_mpfr", _i32, [_voidp, C.POINTER(_RivalInput), _size, _voidp, _u32, C.POINTER(_voidp), _size])
_mpfr = C.CDLL(C.util.find_library("mpfr") or "libmpfr.so")
_mpfr_get_d = _mpfr.mpfr_get_d
_mpfr_get_d.argtypes = [_voidp, C.c_int]
_mpfr_get_d.restype = C.c_double
_mpfr_zero_p = _mpfr.mpfr_zero_p
_mpfr_zero_p.argtypes = [_voidp]
_mpfr_zero_p.restype = C.c_int
_mpfr_number_p = _mpfr.mpfr_number_p
_mpfr_number_p.argtypes = [_voidp]
_mpfr_number_p.restype = C.c_int
_mpfr_get_prec = _mpfr.mpfr_get_prec
_mpfr_get_prec.argtypes = [_voidp]
_mpfr_get_prec.restype = C.c_long
_mpfr_get_str = _mpfr.mpfr_get_str
_mpfr_get_str.argtypes = [_voidp, C.POINTER(C.c_long), C.c_int, C.c_size_t, _voidp, C.c_int]
_mpfr_get_str.restype = _voidp

def _mpfr_to_int(ptr) -> int:
    if not _mpfr_number_p(ptr):
        raise OverflowError("int64 output is NaN or infinite")
    precision = _mpfr_get_prec(ptr)
    exponent = C.c_long()
    digits = C.create_string_buffer(precision + 2)
    _mpfr_get_str(digits, C.byref(exponent), 2, precision, ptr, 0)
    text = digits.value.decode("ascii")
    negative = text.startswith("-")
    if negative:
        text = text[1:]
    significand = int(text, 2) if text else 0
    shift = exponent.value - len(text)
    if significand == 0:
        result = 0
    elif shift >= 0:
        if exponent.value > 64:
            raise OverflowError("rounded result is outside the int64 range")
        result = significand << shift
    else:
        right = -shift
        if right >= significand.bit_length() or significand & ((1 << right) - 1):
            raise RuntimeError("int64 output MPFR value is not integral")
        result = significand >> right
    if negative:
        result = -result
    if result < -(1 << 63) or result > (1 << 63) - 1:
        raise OverflowError("rounded result is outside the int64 range")
    return result
_set_profiling = _fn("rival_machine_set_profiling", _i32, [_voidp, C.c_bool])
_get_profiling = _fn("rival_machine_get_profiling", C.c_bool, [_voidp])
_profiler_reset = _fn("rival_machine_profiler_reset", _i32, [_voidp])
_profiler_executions = _fn("rival_machine_profiler_executions", _i32, [_voidp, C.POINTER(_Execution), _size, C.POINTER(_size)])
_instruction_names = _fn("rival_machine_instruction_names", _i32, [_voidp, C.POINTER(C.POINTER(_charp)), C.POINTER(_size)])
_iterations = _fn("rival_machine_iterations", _u32, [_voidp])
_bumps = _fn("rival_machine_bumps", _u32, [_voidp])


def _check(status: int) -> None:
    if status:
        error = _ERRORS.get(status, RivalError)
        raise error(f"Rival call failed with status {status}")


_UNARY = {
    "neg": UnaryOp.NEG, "abs": UnaryOp.FABS,
    "sqrt": UnaryOp.SQRT, "cbrt": UnaryOp.CBRT, "pow2": UnaryOp.POW2,
    "exp": UnaryOp.EXP, "exp2": UnaryOp.EXP2, "expm1": UnaryOp.EXPM1,
    "log": UnaryOp.LOG, "log2": UnaryOp.LOG2, "log10": UnaryOp.LOG10,
    "log1p": UnaryOp.LOG1P, "logb": UnaryOp.LOGB, "sin": UnaryOp.SIN,
    "cos": UnaryOp.COS, "tan": UnaryOp.TAN, "asin": UnaryOp.ASIN,
    "acos": UnaryOp.ACOS, "atan": UnaryOp.ATAN, "sinh": UnaryOp.SINH,
    "cosh": UnaryOp.COSH, "tanh": UnaryOp.TANH, "asinh": UnaryOp.ASINH,
    "acosh": UnaryOp.ACOSH, "atanh": UnaryOp.ATANH, "erf": UnaryOp.ERF,
    "erfc": UnaryOp.ERFC, "lgamma": UnaryOp.LGAMMA, "tgamma": UnaryOp.TGAMMA,
    "rint": UnaryOp.RINT, "round": UnaryOp.ROUND, "ceil": UnaryOp.CEIL,
    "floor": UnaryOp.FLOOR, "trunc": UnaryOp.TRUNC, "not": UnaryOp.NOT,
    "error": UnaryOp.ERROR,
}
_BINARY = {name: code for name, code in (
    ("add", BinaryOp.ADD), ("sub", BinaryOp.SUB), ("mul", BinaryOp.MUL),
    ("div", BinaryOp.DIV), ("pow", BinaryOp.POW), ("hypot", BinaryOp.HYPOT),
    ("fmin", BinaryOp.FMIN), ("fmax", BinaryOp.FMAX), ("fdim", BinaryOp.FDIM),
    ("copysign", BinaryOp.COPYSIGN), ("fmod", BinaryOp.FMOD),
    ("remainder", BinaryOp.REMAINDER), ("atan2", BinaryOp.ATAN2),
    ("and_", BinaryOp.AND), ("or_", BinaryOp.OR), ("xor", BinaryOp.NE),
    ("eq", BinaryOp.EQ), ("ne", BinaryOp.NE), ("lt", BinaryOp.LT),
    ("le", BinaryOp.LE), ("gt", BinaryOp.GT), ("ge", BinaryOp.GE),
)}
_UNARY["not_"] = UnaryOp.NOT


def _lower(node: Expression, builder: int, memo: dict) -> int:
    # Identity keys avoid invoking symbolic equality and preserve shared nodes.
    key = id(node)
    if key in memo:
        return memo[key]
    kind = node._kind
    if kind == "literal":
        if node.type == "bool":
            handle = _expr_f64(builder, float(node._value))
        else:
            exact = node._args[0]
            handle = _expr_bigrational(
                builder, str(Decimal(exact.numerator)).encode(),
                str(Decimal(exact.denominator)).encode())
    elif kind == "var":
        handle = _expr_var(builder, node._value.encode())
    elif kind == "constant":
        if node._value == "NAN":
            handle = _expr_f64(builder, math.nan)
        else:
            handle = {"PI": _expr_pi, "E": _expr_e, "INF": _expr_inf}[node._value](builder)
    else:
        args = [_lower(arg, builder, memo) for arg in node._args]
        if kind in _UNARY:
            handle = _expr_unary(builder, int(_UNARY[kind]), *args)
        elif kind in _BINARY:
            handle = _expr_binary(builder, int(_BINARY[kind]), *args)
        else:
            code = {"ite": TernaryOp.IF, "fma": TernaryOp.FMA}[kind]
            handle = _expr_ternary(builder, int(code), *args)
    if handle == INVALID_EXPR:
        raise ValueError(f"Could not compile expression: {node}")
    memo[key] = handle
    return handle


_MIN_I64 = -(1 << 63)
_MAX_I64 = (1 << 63) - 1
_MAX_U64 = (1 << 64) - 1


def _validate_input(value: object, expected: Optional[str], name: str) -> None:
    if expected == "bool" and not isinstance(value, bool):
        raise TypeError(f"Input {name!r} must be bool")
    if expected == "real" and isinstance(value, bool):
        raise TypeError(f"Input {name!r} must be a real input, not bool")
    if not isinstance(value, (bool, int, float, Fraction, str)):
        raise TypeError(f"Input {name!r} must be int, float, bool, Fraction, or str")


def _encode_input(value: object) -> tuple[_RivalInput, object]:
    """Return the ABI value and storage to retain through the native call."""
    def tagged(kind, **fields):
        return _RivalInput(kind, _InputValue(**fields)), None

    def text_input(text):
        if "\0" in text:
            raise ValueError("Input string contains an embedded NUL character")
        owner = text.encode("utf-8")
        return _RivalInput(_InputKind.TEXT, _InputValue(text=owner)), owner

    if isinstance(value, bool):
        return tagged(_InputKind.BOOL, bool_value=value)
    if isinstance(value, int):
        if _MIN_I64 <= value <= _MAX_I64:
            return tagged(_InputKind.I64, i64_value=value)
        if 0 <= value <= _MAX_U64:
            return tagged(_InputKind.U64, u64_value=value)
        return text_input(str(Decimal(value)))
    if isinstance(value, Fraction):
        numerator, denominator = value.numerator, value.denominator
        if _MIN_I64 <= numerator <= _MAX_I64 and 1 <= denominator <= _MAX_U64:
            owner = _RivalRational(numerator, denominator)
            return _RivalInput(_InputKind.RATIONAL, _InputValue(rational_value=C.cast(C.pointer(owner), _voidp))), owner
        return text_input(f"{Decimal(numerator)}/{Decimal(denominator)}")
    if isinstance(value, str):
        return text_input(value)
    if isinstance(value, float):
        return tagged(_InputKind.F64, f64_value=value)
    raise TypeError(f"Unsupported input type: {type(value).__name__}")


class _Evaluator:
    """A compiled Rival expression set. Close it when finished."""

    def __init__(self, handle: int, variables: Sequence[str], input_types: Mapping[str, Optional[str]], discs: Sequence[str], roundings: Sequence[Optional[_PublicRounding]]):
        self._handle = handle
        self.variables = tuple(variables)
        self.input_types = dict(input_types)
        self.discs = tuple(discs)
        self.roundings = tuple(roundings)
        self.output_count = len(discs)

    def close(self) -> None:
        if self._handle:
            _machine_free(self._handle)
            self._handle = None

    def __enter__(self):
        if not self._handle:
            raise RuntimeError("Machine is closed")
        return self

    def __exit__(self, *_exc):
        self.close()

    def apply(self, *point: object):
        # Require every output to be valid and correctly rounded.
        policy = OutputPolicy.REQUIRE_ALL

        if not self._handle:
            raise RuntimeError("Machine is closed")
        if len(point) != len(self.variables):
            raise ValueError(f"Expected {len(self.variables)} input value(s) in variable order {self.variables}")

        for name, value in zip(self.variables, point):
            _validate_input(value, self.input_types[name], name)

        encoded = [_encode_input(value) for value in point]
        # Keep encoded alive: it owns text, rational storage, and MPFR owners.
        args = (_RivalInput * len(encoded))(*(item for item, owner in encoded))
        out = (_voidp * self.output_count)()
        _check(_apply_any(self._handle, args, len(args), None, int(policy), out, len(out)))
        mpfr_roundings = {
            _PublicRounding.nearest: 0, _PublicRounding.toward_zero: 1,
            _PublicRounding.up: 2, _PublicRounding.down: 3,
            _PublicRounding.away_zero: 4,
        }
        values = tuple(
            (not _mpfr_zero_p(ptr)) if typ == "bool" else _mpfr_to_int(ptr) if typ == "int64"
            else _mpfr_get_d(ptr, mpfr_roundings[rounding or _PublicRounding.nearest])
            for ptr, typ, rounding in zip(out, self.discs, self.roundings)
        )
        return values[0] if self.output_count == 1 else values

    @property
    def profiling_enabled(self) -> bool:
        return bool(_get_profiling(self._handle))

    @profiling_enabled.setter
    def profiling_enabled(self, enabled: bool) -> None:
        _check(_set_profiling(self._handle, bool(enabled)))

    @property
    def profiling_info(self) -> list[dict[str, object]]:
        """Return a snapshot of recorded instruction executions."""
        names_ptr = C.POINTER(_charp)()
        name_count = _size()
        _check(_instruction_names(self._handle, C.byref(names_ptr), C.byref(name_count)))
        names = [names_ptr[i].decode("utf-8") for i in range(name_count.value)]

        count = _size()
        _check(_profiler_executions(self._handle, None, 0, C.byref(count)))
        records = (_Execution * count.value)()
        _check(_profiler_executions(self._handle, records, len(records), C.byref(count)))
        return [
            {"instruction": names[record.instruction_idx],
             "precision": record.precision,
             "time_ms": record.time_ms,
             "iteration": record.iteration}
            for record in records[:count.value]
        ]

    def reset_profiling(self) -> None:
        """Clear recorded instruction executions."""
        _check(_profiler_reset(self._handle))


@dataclass(frozen=True, init=False)
class _Output:
    """An expression with float64, int64, or boolean output."""

    expr: Expression
    dtype: _DType

    def __init__(self, expr: Expression, *, dtype: _DType):
        _require(expr)
        if not isinstance(dtype, _DType):
            raise TypeError("dtype must be r.float64, r.int64, or r.bool (optionally configured with rnd)")
        _require(expr, "bool" if dtype.name == "bool" else "real")
        object.__setattr__(self, "expr", expr)
        object.__setattr__(self, "dtype", dtype)


def _compile(variables, exprs, max_precision, profile_capacity):
    """Build a fresh evaluator without changing the public machine."""
    itypes = {var._value: var.type for var in variables}
    variables = tuple(itypes)
    discs = [expr.dtype.name for expr in exprs]
    disc_types = {"bool": DiscType.BOOL, "float64": DiscType.F64, "int64": DiscType.BF70}
    names = (_charp * len(variables))(*(v.encode() for v in variables))
    builder = _voidp()
    _check(_builder_new(names, len(names), C.byref(builder)))
    options = _voidp()
    machine = _voidp()
    try:
        memo = {}
        handles = [_lower(output.expr, builder, memo) for output in exprs]
        rounded_handles = []
        for expr, handle in zip(exprs, handles):
            if expr.dtype.name != "int64":
                rounded_handles.append(handle)
            elif expr.dtype.rnd is _PublicRounding.nearest:
                rounded_handles.append(_expr_unary(builder, int(UnaryOp.ROUND), handle))
            elif expr.dtype.rnd is _PublicRounding.toward_zero:
                rounded_handles.append(_expr_unary(builder, int(UnaryOp.TRUNC), handle))
            elif expr.dtype.rnd is _PublicRounding.up:
                rounded_handles.append(_expr_unary(builder, int(UnaryOp.CEIL), handle))
            elif expr.dtype.rnd is _PublicRounding.down:
                rounded_handles.append(_expr_unary(builder, int(UnaryOp.FLOOR), handle))
            else:  # away_zero = ceil(x) for x >= 0, floor(x) otherwise.
                zero = _expr_f64(builder, 0.0)
                nonnegative = _expr_binary(builder, int(BinaryOp.GE), handle, zero)
                up = _expr_unary(builder, int(UnaryOp.CEIL), handle)
                down = _expr_unary(builder, int(UnaryOp.FLOOR), handle)
                rounded_handles.append(
                    _expr_ternary(builder, int(TernaryOp.IF), nonnegative, up, down)
                )
        handles = rounded_handles
        if any(handle == INVALID_EXPR for handle in handles):
            raise ValueError("Could not compile expression")
        _check(_options_new(C.byref(options)))
        _check(_options_max_precision(options, max_precision))
        _check(_options_profile_capacity(options, profile_capacity))
        handle_array = (_u32 * len(handles))(*handles)
        types = (_DiscretizationCode * len(handles))(*(
            _DiscretizationCode(
                int(disc_types[expr.dtype.name]),
                int(expr.dtype.rnd.value if expr.dtype.rnd is not None else Rounding.NEAREST),
            )
            for expr in exprs
        ))
        _check(_machine_new(builder, handle_array, types, len(handles), options, C.byref(machine)))
        return _Evaluator(machine.value, variables, itypes, discs, [expr.dtype.rnd for expr in exprs])
    finally:
        if options:
            _options_free(options)
        _builder_free(builder)


class Machine:
    """Ordered symbolic inputs and outputs, compiled on each successful add()."""

    def __init__(self, *, max_precision: int = 10000, profile_capacity: int = 10000):
        for name, value, upper in (("max_precision", max_precision, 2**32 - 1),
                                   ("profile_capacity", profile_capacity, 2**(C.sizeof(_size) * 8) - 1)):
            if isinstance(value, bool) or not isinstance(value, int):
                raise TypeError(f"{name} must be an integer")
            lower = 0 if name == "profile_capacity" else 1
            if not lower <= value <= upper:
                raise ValueError(f"{name} must be between {lower} and {upper}")
        # Native calls release the GIL and return pointers owned by this machine.
        self._lock = Lock()
        self._max_precision = max_precision
        self._profile_capacity = profile_capacity
        self._identity = object()
        self._vars = []
        self._outputs = []
        self._compiled = None
        self._closed = False
        self._profiling = False

    def _check_open(self):
        if self._closed:
            raise RuntimeError("Machine is closed")

    def _variable(self, name, type):
        self._check_open()
        if not isinstance(name, str) or not name.isidentifier() or keyword.iskeyword(name):
            raise ValueError("Variable names must be Python identifiers, excluding keywords")
        if name in {"PI", "E", "INF", "NAN"}:
            raise ValueError(f"Variable name {name!r} is reserved for a constant")
        if name in self.variables:
            raise ValueError(f"Variable name {name!r} is declared more than once")
        variable = Expression("var", type, _value=name, _owner=self._identity)
        variables = [*self._vars, variable]
        # Keep apply's input signature current even when a variable is declared
        # after the first output. Empty machines still allocate nothing native.
        if self._outputs:
            self._rebuild(variables, self._outputs)
        self._vars = variables
        return variable

    def real_var(self, name):
        with self._lock:
            return self._variable(name, "real")

    def real_vars(self, *names):
        """Declare multiple real variables and return them in declaration order."""
        with self._lock:
            return tuple(self._variable(name, "real") for name in names)

    def bool_var(self, name):
        with self._lock:
            return self._variable(name, "bool")

    def bool_vars(self, *names):
        """Declare multiple boolean variables and return them in declaration order."""
        with self._lock:
            return tuple(self._variable(name, "bool") for name in names)

    def _rebuild(self, variables, outputs):
        replacement = _compile(variables, outputs, self._max_precision, self._profile_capacity)
        try:
            replacement.profiling_enabled = self._profiling
        except BaseException:
            replacement.close()
            raise
        previous = self._compiled
        self._compiled = replacement
        if previous is not None:
            previous.close()

    def add(self, expr, *, dtype):
        """Register an output and recompile all outputs; failure leaves state intact."""
        with self._lock:
            self._check_open()
            output = _Output(expr, dtype=dtype)
            if expr._owner is not None and expr._owner is not self._identity:
                raise ValueError("Expression belongs to a different machine")
            outputs = [*self._outputs, output]
            self._rebuild(self._vars, outputs)
            self._outputs = outputs

    def apply(self, *point):
        """Evaluate inputs in variable declaration order."""
        with self._lock:
            self._check_open()
            if self._compiled is None:
                raise RuntimeError("Machine has no output expressions")
            return self._compiled.apply(*point)

    @property
    def variables(self):
        return tuple(var._value for var in self._vars)

    @property
    def input_types(self):
        return {var._value: var.type for var in self._vars}

    @property
    def discs(self):
        return tuple(output.dtype.name for output in self._outputs)

    @property
    def dtypes(self):
        return tuple(output.dtype for output in self._outputs)

    @property
    def roundings(self):
        return tuple(output.dtype.rnd for output in self._outputs)

    @property
    def output_count(self):
        return len(self._outputs)

    @property
    def profiling_enabled(self):
        with self._lock:
            self._check_open()
            return self._profiling

    @profiling_enabled.setter
    def profiling_enabled(self, enabled):
        with self._lock:
            self._check_open()
            enabled = bool(enabled)
            if self._compiled is not None:
                self._compiled.profiling_enabled = enabled
            self._profiling = enabled

    @property
    def profiling_info(self):
        with self._lock:
            self._check_open()
            return [] if self._compiled is None else self._compiled.profiling_info

    def reset_profiling(self):
        with self._lock:
            self._check_open()
            if self._compiled is not None:
                self._compiled.reset_profiling()

    def close(self):
        with self._lock:
            if self._compiled is not None:
                self._compiled.close()
                self._compiled = None
            self._closed = True

    def __enter__(self):
        with self._lock:
            self._check_open()
            return self

    def __exit__(self, *_exc):
        self.close()

    def __del__(self):
        if getattr(self, "_compiled", None) is not None:
            self.close()

    def __repr__(self):
        variables = "\n".join(f"        {var}: {var.type}," for var in self._vars)
        outputs = "\n".join(
            f"        (expr={output.expr}, dtype={output.dtype!r}),"
            for output in self._outputs)
        state = "closed=True, " if self._closed else ""
        return (f"RivalMachine({state}\n    vars=[\n{variables}\n    ],\n"
                f"    exprs=[\n{outputs}\n    ],\n)")


def machine(*, max_precision=10000, profile_capacity=10000):
    """Create a Python machine; native allocation starts with the first add()."""
    return Machine(max_precision=max_precision, profile_capacity=profile_capacity)
