"""Compile symbolic expressions and evaluate them on a Rival machine."""

from __future__ import annotations

import ctypes as C
import keyword
import math
from enum import Enum
from fractions import Fraction
from itertools import islice
from threading import Lock

from . import _ffi as ffi
from ._ops import OPS
from ._expressions import Expression, _expression, _fraction_text, _integer_text, _require


class _DType(Enum):
    # Values match RivalDiscType in the C API.
    bool = 0
    float64 = 2

    def __repr__(self):
        return f"r.{self.name}"


def _compile_expr(node: Expression, builder: int, memo: dict) -> int:
    # Identity keys avoid invoking symbolic equality and preserve shared nodes.
    key = id(node)
    if key in memo:
        return memo[key]
    kind = node._kind
    if kind == "literal":
        value = node._value
        if isinstance(value, (bool, float)):
            handle = ffi.expr_f64(builder, float(value))
        elif isinstance(value, int):
            handle = ffi.expr_bigint(builder, _integer_text(value).encode())
        elif isinstance(value, str):
            handle = ffi.expr_real_text(builder, value.encode())
            if handle == ffi.INVALID_EXPR:
                raise ValueError(f"Invalid real literal: {value!r}")
        elif isinstance(value, Fraction):
            handle = ffi.expr_bigrational(
                builder, _integer_text(value.numerator).encode(),
                _integer_text(value.denominator).encode())
        else:
            raise TypeError(f"Unsupported literal type: {type(value).__name__}")
    elif kind == "var":
        handle = ffi.expr_var(builder, node._value.encode())
    elif kind == "constant":
        if node._value == "NAN":
            handle = ffi.expr_f64(builder, math.nan)
        else:
            handle = ffi.CONSTANTS[node._value](builder)
    else:
        args = [_compile_expr(arg, builder, memo) for arg in node._args]
        op = OPS[kind]
        # Parameterized operations take their integer parameter before the expression.
        if node._value is not None:
            args.insert(0, node._value)
        handle = op.native(builder, op.code, *args)
    if handle == ffi.INVALID_EXPR:
        raise ValueError(f"Could not compile expression: {node}")
    memo[key] = handle
    return handle


_MIN_I64 = -(1 << 63)
_MAX_I64 = (1 << 63) - 1
_MAX_U64 = (1 << 64) - 1


def _validate_input(value: object, expected: str, name: str) -> None:
    if expected == "bool" and not isinstance(value, bool):
        raise TypeError(f"Input {name!r} must be bool")
    if expected == "real" and (
        isinstance(value, bool)
        or (isinstance(value, str) and value.strip().lower() in ("true", "false"))
    ):
        raise ValueError(f"Input {name!r} must be a real number, got a boolean")
    if not isinstance(value, (bool, int, float, Fraction, str)):
        raise TypeError(f"Input {name!r} must be int, float, bool, Fraction, or str")


def _encode_input(value: object) -> tuple[ffi.RivalInput, object]:
    """Return the ABI value and storage to retain through the native call."""
    def tagged(kind, **fields):
        return ffi.RivalInput(kind, ffi.InputValue(**fields)), None

    def text_input(text):
        if "\0" in text:
            raise ValueError("Input string contains an embedded NUL character")
        owner = text.encode("utf-8")
        return ffi.RivalInput(ffi.InputKind.TEXT, ffi.InputValue(text=owner)), owner

    if isinstance(value, bool):
        return tagged(ffi.InputKind.BOOL, bool_value=value)
    if isinstance(value, int):
        if _MIN_I64 <= value <= _MAX_I64:
            return tagged(ffi.InputKind.I64, i64_value=value)
        if 0 <= value <= _MAX_U64:
            return tagged(ffi.InputKind.U64, u64_value=value)
        return text_input(_integer_text(value))
    if isinstance(value, Fraction):
        numerator, denominator = value.numerator, value.denominator
        if _MIN_I64 <= numerator <= _MAX_I64 and 1 <= denominator <= _MAX_U64:
            owner = ffi.RivalRational(numerator, denominator)
            pointer = C.cast(C.pointer(owner), C.c_void_p)
            payload = ffi.InputValue(rational_value=pointer)
            return ffi.RivalInput(ffi.InputKind.RATIONAL, payload), owner
        return text_input(_fraction_text(value))
    if isinstance(value, str):
        return text_input(value)
    if isinstance(value, float):
        return tagged(ffi.InputKind.F64, f64_value=value)
    raise TypeError(f"Unsupported input type: {type(value).__name__}")


class _CompiledMachine:
    """A compiled Rival expression set. Close it when finished."""

    def __init__(self, native_machine, input_types, dtypes, profile_capacity):
        self._native_machine = native_machine
        self.input_types = input_types
        self.dtypes = dtypes
        # Machine holds its lock through input encoding and output conversion.
        self._args = (ffi.RivalInput * len(input_types))()
        self._out = (C.c_void_p * len(dtypes))()
        self._records = (ffi.Execution * profile_capacity)()

        names_ptr = C.POINTER(C.c_char_p)()
        name_count = C.c_size_t()
        ffi.check(ffi.instruction_names(self._native_machine, C.byref(names_ptr), C.byref(name_count)))
        self._instruction_names = [names_ptr[i].decode("utf-8") for i in range(name_count.value)]

    def close(self) -> None:
        if self._native_machine:
            ffi.machine_free(self._native_machine)
            self._native_machine = None

    def apply(self, *point: object):
        if len(point) != len(self.input_types):
            names = tuple(self.input_types)
            raise ValueError(f"Expected {len(names)} input value(s) in variable order {names}")

        for (name, expected), value in zip(self.input_types.items(), point):
            _validate_input(value, expected, name)

        # Keep text buffers and rational cells alive until the native call returns.
        encoded = [_encode_input(value) for value in point]
        args, out = self._args, self._out
        for i, (item, _) in enumerate(encoded):
            args[i] = item
        status = ffi.apply_any(self._native_machine, args, len(args), None, ffi.REQUIRE_ALL, out, len(out))
        ffi.check(status)
        values = tuple(
            not ffi.mpfr_zero_p(ptr) if dtype is _DType.bool
            else ffi.mpfr_get_d(ptr, ffi.MPFR_RNDN)
            for ptr, dtype in zip(out, self.dtypes)
        )
        return values[0] if len(values) == 1 else values

    def set_profiling(self, enabled: bool) -> None:
        ffi.check(ffi.set_profiling(self._native_machine, enabled))

    @property
    def profiling_info(self) -> list[dict[str, object]]:
        """Return a snapshot of recorded instruction executions."""
        names = self._instruction_names
        records = self._records
        count = C.c_size_t()
        ffi.check(ffi.profiler_executions(self._native_machine, records, len(records), C.byref(count)))
        return [
            {"instruction": "adjust" if record.instruction_idx == -1 else names[record.instruction_idx],
             "precision": record.precision,
             "time_ms": record.time_ms,
             "iteration": record.iteration}
            for record in islice(records, count.value)
        ]

    def reset_profiling(self) -> None:
        """Clear recorded instruction executions."""
        ffi.check(ffi.profiler_reset(self._native_machine))


def _compile(variables, outputs, max_precision, profile_capacity, profiling):
    """Build a fresh evaluator without changing the public machine."""
    input_types = {var._value: var.type for var in variables}
    dtypes = tuple(dtype for _, dtype in outputs)
    names = (C.c_char_p * len(input_types))(*(name.encode() for name in input_types))
    builder = C.c_void_p()
    ffi.check(ffi.builder_new(names, len(names), C.byref(builder)))
    options = C.c_void_p()
    machine = C.c_void_p()
    try:
        memo = {}
        handles = [_compile_expr(expr, builder, memo) for expr, _ in outputs]
        ffi.check(ffi.options_new(C.byref(options)))
        ffi.check(ffi.options_max_precision(options, max_precision))
        ffi.check(ffi.options_profile_capacity(options, profile_capacity))
        handle_array = (C.c_uint32 * len(handles))(*handles)
        types = (C.c_uint32 * len(dtypes))(*(dtype.value for dtype in dtypes))
        ffi.check(ffi.machine_new(builder, handle_array, types, len(handles), options, C.byref(machine)))
        compiled = _CompiledMachine(machine.value, input_types, dtypes, profile_capacity)
        compiled.set_profiling(profiling)
        machine = None  # compiled now owns the native machine.
        return compiled
    finally:
        if machine:
            ffi.machine_free(machine.value)
        if options:
            ffi.options_free(options)
        ffi.builder_free(builder)


class Machine:
    """Ordered symbolic inputs and outputs, compiled on each successful add()."""

    def __init__(self, *, max_precision: int = 10000, profile_capacity: int = 10000):
        for name, value, upper in (("max_precision", max_precision, 2**32 - 1),
                                   ("profile_capacity", profile_capacity, 2**(C.sizeof(C.c_size_t) * 8) - 1)):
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

    def _declare_variable(self, name, var_type):
        self._check_open()
        if not isinstance(name, str) or not name.isidentifier() or keyword.iskeyword(name):
            raise ValueError("Variable names must be Python identifiers, excluding keywords")
        if name in {"PI", "E", "INF", "NAN"}:
            raise ValueError(f"Variable name {name!r} is reserved for a constant")
        if name in self.variables:
            raise ValueError(f"Variable name {name!r} is declared more than once")
        variable = _expression("var", var_type, value=name, owner=self._identity)
        variables = [*self._vars, variable]
        # Keep apply's input signature current even when a variable is declared
        # after the first output. Empty machines still allocate nothing native.
        if self._compiled is not None:
            self._recompile(variables, self._outputs)
        self._vars = variables
        return variable

    def real_var(self, name):
        with self._lock:
            return self._declare_variable(name, "real")

    def real_vars(self, *names):
        """Declare multiple real variables and return them in declaration order."""
        with self._lock:
            return tuple(self._declare_variable(name, "real") for name in names)

    def bool_var(self, name):
        with self._lock:
            return self._declare_variable(name, "bool")

    def bool_vars(self, *names):
        """Declare multiple boolean variables and return them in declaration order."""
        with self._lock:
            return tuple(self._declare_variable(name, "bool") for name in names)

    def _recompile(self, variables, outputs):
        replacement = _compile(
            variables, outputs, self._max_precision, self._profile_capacity, self._profiling,
        )
        previous = self._compiled
        self._compiled = replacement
        if previous is not None:
            previous.close()

    def add(self, expr, *, dtype):
        """Register an output and recompile all outputs; failure leaves state intact."""
        with self._lock:
            self._check_open()
            if not isinstance(dtype, _DType):
                raise TypeError("dtype must be r.float64 or r.bool")
            _require(expr, "bool" if dtype is _DType.bool else "real")
            if expr._owner is not None and expr._owner is not self._identity:
                raise ValueError("Expression belongs to a different machine")
            outputs = [*self._outputs, (expr, dtype)]
            self._recompile(self._vars, outputs)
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
    def dtypes(self):
        return tuple(dtype for _, dtype in self._outputs)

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
                self._compiled.set_profiling(enabled)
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

    def __copy__(self):
        raise TypeError("Rival machines cannot be copied")

    def __deepcopy__(self, memo):
        raise TypeError("Rival machines cannot be copied")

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
            f"        (expr={expr}, dtype={dtype!r}),"
            for expr, dtype in self._outputs)
        state = "closed=True, " if self._closed else ""
        return (f"RivalMachine({state}\n    vars=[\n{variables}\n    ],\n"
                f"    exprs=[\n{outputs}\n    ],\n)")


def machine(*, max_precision=10000, profile_capacity=10000):
    """Create a Python machine; native allocation starts with the first add()."""
    return Machine(max_precision=max_precision, profile_capacity=profile_capacity)
