import os
import unittest
from pathlib import Path
from unittest.mock import patch

from rival import _ffi as ffi


class LibraryLoadingTest(unittest.TestCase):
    def test_explicit_library_takes_priority(self):
        with patch.dict(os.environ, RIVAL_LIBRARY="custom.so"), patch("pathlib.Path.is_file") as check:
            self.assertEqual(ffi._library_path(), Path.cwd() / "custom.so")
            check.assert_not_called()

    @patch.dict(os.environ, RIVAL_LIBRARY="")
    def test_platform_fallbacks(self):
        for system, filename, mpfr in [
            ("Windows", "rival_ffi.dll", "libmpfr-6.dll"),
            ("Darwin", "librival_ffi.dylib", "libmpfr.6.dylib"),
            ("Linux", "librival_ffi.so", "libmpfr.so.6"),
        ]:
            with self.subTest(system=system), patch("platform.system", return_value=system), \
                 patch("pathlib.Path.is_file", return_value=True), \
                 patch("ctypes.util.find_library", return_value=None), patch("ctypes.CDLL") as load:
                self.assertEqual(ffi._library_path().name, filename)
                ffi._load_mpfr()
                load.assert_called_once_with(mpfr)

    def test_windows_resolves_versioned_mpfr_on_path(self):
        dll = r"C:\msys64\mingw64\bin\libmpfr-6.dll"
        with patch("platform.system", return_value="Windows"), \
             patch("ctypes.util.find_library", side_effect={"libmpfr-6.dll": dll}.get), \
             patch("ctypes.CDLL") as load:
            ffi._load_mpfr()
            load.assert_called_once_with(dll)

    def test_unknown_platform_has_no_linux_fallback(self):
        with patch("platform.system", return_value="FreeBSD"), patch.dict(os.environ, clear=True), \
             patch("ctypes.util.find_library", return_value=None), patch("ctypes.CDLL") as load:
            with self.assertRaisesRegex(ffi.ABIError, "FreeBSD"):
                ffi._library_path()
            with self.assertRaisesRegex(ffi.ABIError, "FreeBSD"):
                ffi._load_mpfr()
            load.assert_not_called()
            os.environ["RIVAL_LIBRARY"] = "/custom/rival.so"
            self.assertEqual(ffi._library_path(), Path("/custom/rival.so").absolute())

    def test_missing_mpfr(self):
        with patch("ctypes.util.find_library", return_value="missing"), \
             patch("ctypes.CDLL", side_effect=OSError("missing")):
            with self.assertRaisesRegex(ffi.ABIError, "MPFR"):
                ffi._load_mpfr()
