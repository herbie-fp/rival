"""Native library loading, ABI declarations and status codes."""

import ctypes as C
import ctypes.util
import os
import platform
from enum import IntEnum
from pathlib import Path

ABI_VERSION = 4
INVALID_EXPR = 0xFFFFFFFF
REQUIRE_ALL = 0
MPFR_RNDN = 0  # Round to nearest, ties to even.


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
    override = os.environ.get("RIVAL_LIBRARY")
    if override:
        return Path(override).absolute()

    system = platform.system()
    machine = platform.machine().lower()
    arch = {"amd64": "x86_64", "aarch64": "aarch64", "arm64": "aarch64"}.get(machine, machine)
    if system == "Windows":
        subdir, filename = f"{arch}-windows", "rival_ffi.dll"
    elif system == "Darwin":
        subdir, filename = f"{arch}-apple-darwin", "librival_ffi.dylib"
    elif system == "Linux":
        subdir, filename = f"{arch}-unknown-linux-gnu", "librival_ffi.so"
    else:
        raise ABIError(f"No packaged Rival library for {system} {arch}. Set RIVAL_LIBRARY explicitly.")
    packaged = Path(__file__).parent / "private" / "native" / subdir / filename
    if packaged.is_file():
        return packaged
    # Editable installs import directly from the source tree. The setup build
    # compiles the Rust library into the repository's Cargo target directory,
    # rather than copying it into the source package as it does for wheels.
    source_root = Path(__file__).resolve().parents[2]
    for profile in ("release", "debug"):
        built = source_root / "rival-ffi" / "target" / profile / filename
        if built.is_file():
            return built
    raise ABIError(f"Rival native library not found for {system} {arch}; looked for {packaged}")


try:
    _lib = C.CDLL(str(_library_path()))
except OSError as exc:
    raise ABIError(f"Could not load Rival native library: {exc}") from exc


def _fn(name: str, restype, argtypes):
    try:
        fn = getattr(_lib, name)
    except AttributeError as exc:
        raise ABIError(f"Native Rival library is missing required symbol {name}; rebuild rival-ffi") from exc
    fn.restype = restype
    fn.argtypes = argtypes
    return fn


_voidp = C.c_void_p
_size = C.c_size_t
_u32 = C.c_uint32
_i32 = C.c_int32
_charp = C.c_char_p


class InputKind(IntEnum):
    TEXT = 0
    F64 = 1
    BOOL = 2
    I64 = 3
    U64 = 4
    MPFR = 5
    RATIONAL = 6


class RivalRational(C.Structure):
    _fields_ = [("numerator", C.c_int64), ("denominator", C.c_uint64)]


class InputValue(C.Union):
    _fields_ = [("text", _charp), ("f64_value", C.c_double),
                ("bool_value", C.c_bool), ("i64_value", C.c_int64),
                ("u64_value", C.c_uint64), ("mpfr_value", _voidp),
                ("rational_value", _voidp)]


class RivalInput(C.Structure):
    _fields_ = [("kind", _u32), ("value", InputValue)]


class Execution(C.Structure):
    _fields_ = [("instruction_idx", _i32), ("precision", _u32),
                ("time_ms", C.c_double), ("iteration", _u32)]


version = _fn("rival_version", _u32, [])

if version() != ABI_VERSION:
    raise ABIError(f"Rival ABI mismatch: expected {ABI_VERSION}, got {version()}")

builder_new = _fn("rival_expr_builder_new", _i32, [C.POINTER(_charp), _size, C.POINTER(_voidp)])
builder_free = _fn("rival_expr_builder_free", None, [_voidp])
expr_var = _fn("rival_expr_var", _u32, [_voidp, _charp])
expr_f64 = _fn("rival_expr_f64", _u32, [_voidp, C.c_double])
expr_real_text = _fn("rival_expr_real_text", _u32, [_voidp, _charp])
expr_bigint = _fn("rival_expr_bigint", _u32, [_voidp, _charp])
expr_bigrational = _fn("rival_expr_bigrational", _u32, [_voidp, _charp, _charp])
expr_pi = _fn("rival_expr_pi", _u32, [_voidp])
expr_e = _fn("rival_expr_e", _u32, [_voidp])
expr_inf = _fn("rival_expr_infinity", _u32, [_voidp])
CONSTANTS = {"PI": expr_pi, "E": expr_e, "INF": expr_inf}

expr_unary_param = _fn("rival_expr_unary_param", _u32, [_voidp, _u32, _u32, _u32])
expr_unary = _fn("rival_expr_unary", _u32, [_voidp, _u32, _u32])
expr_binary = _fn("rival_expr_binary", _u32, [_voidp, _u32, _u32, _u32])
expr_ternary = _fn("rival_expr_ternary", _u32, [_voidp, _u32, _u32, _u32, _u32])

options_new = _fn("rival_machine_options_new", _i32, [C.POINTER(_voidp)])
options_free = _fn("rival_machine_options_free", None, [_voidp])
options_max_precision = _fn("rival_machine_options_set_max_precision", _i32, [_voidp, _u32])
options_profile_capacity = _fn("rival_machine_options_set_profile_capacity", _i32, [_voidp, _size])

machine_new = _fn(
    "rival_machine_new", _i32,
    [_voidp, C.POINTER(_u32), C.POINTER(_u32), _size, _voidp, C.POINTER(_voidp)],
)
machine_free = _fn("rival_machine_free", None, [_voidp])
apply_any = _fn(
    "rival_machine_apply_any_to_mpfr", _i32,
    [_voidp, C.POINTER(RivalInput), _size, _voidp, _u32, C.POINTER(_voidp), _size],
)


def _load_mpfr():
    system = platform.system()
    fallbacks = {
        "Linux": ("libmpfr.so.6", "libmpfr.so"),
        "Darwin": ("libmpfr.6.dylib", "libmpfr.dylib"),
        "Windows": ("libmpfr-6.dll", "libmpfr.dll", "mpfr.dll"),
    }
    try:
        found = C.util.find_library("mpfr")
    except OSError as exc:
        raise ABIError(f"Could not locate MPFR on {system}: {exc}") from exc

    candidates = fallbacks.get(system, ())
    if found:
        candidates = (found, *candidates)
    if not candidates:
        raise ABIError(f"Could not locate MPFR on {system}")

    for name in dict.fromkeys(candidates):
        try:
            # Windows CDLL does not search PATH for bare DLL names.
            if system == "Windows" and not os.path.isabs(name):
                name = C.util.find_library(name) or name
            return C.CDLL(name)
        except OSError as exc:
            last_error = exc
    raise ABIError(
        f"Could not load MPFR on {system}. Install the MPFR runtime library: {last_error}"
    ) from last_error


_mpfr = _load_mpfr()
try:
    mpfr_get_d = _mpfr.mpfr_get_d
    mpfr_zero_p = _mpfr.mpfr_zero_p
except AttributeError as exc:
    raise ABIError(f"MPFR is missing a required symbol: {exc}") from exc

mpfr_get_d.argtypes = [_voidp, C.c_int]
mpfr_get_d.restype = C.c_double
mpfr_zero_p.argtypes = [_voidp]
mpfr_zero_p.restype = C.c_int

set_profiling = _fn("rival_machine_set_profiling", _i32, [_voidp, C.c_bool])
profiler_reset = _fn("rival_machine_profiler_reset", _i32, [_voidp])
profiler_executions = _fn(
    "rival_machine_profiler_executions", _i32,
    [_voidp, C.POINTER(Execution), _size, C.POINTER(_size)],
)
instruction_names = _fn(
    "rival_machine_instruction_names", _i32,
    [_voidp, C.POINTER(C.POINTER(_charp)), C.POINTER(_size)],
)


def check(status: int) -> None:
    if status:
        error = _ERRORS.get(status, RivalError)
        raise error(f"Rival call failed with status {status}")
