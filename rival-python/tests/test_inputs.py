"""Run with unittest discover; set RIVAL_LIBRARY to a built FFI library."""
import ctypes as C
from decimal import Decimal
from fractions import Fraction
import unittest

import rival as r
from rival._machine import _encode_input


class InputsTest(unittest.TestCase):
    def test_reuse_buffers_across_input_types(self):
        with r.machine() as m:
            x, y = m.real_vars("x", "y")
            m.add(x, dtype=r.float64)
            m.add(y, dtype=r.float64)
            args, out = m._compiled._args, m._compiled._out
            self.assertEqual(m.apply("1.5", Fraction(1, 4)), (1.5, 0.25))
            with self.assertRaises(r.MisuseError):
                m.apply(3, "invalid")
            self.assertEqual(m.apply(Fraction(1, 2), "4"), (0.5, 4.0))
            self.assertEqual(m.apply(7, -2.5), (7.0, -2.5))
            self.assertIs(m._compiled._args, args)
            self.assertIs(m._compiled._out, out)

    def test_tags_and_boundaries(self):
        cases = [
            (False, 2), (True, 2), (1.25, 1), ("1/3", 0),
            (-(2**63), 3), (2**63 - 1, 3), (2**63, 4),
            (2**64 - 1, 4), (-(2**63) - 1, 0), (2**64, 0),
            (Fraction(-(2**63), 3), 6), (Fraction(2**63 - 1, 2), 6),
            (Fraction(1, 2**64 - 1), 6), (Fraction(1, 2**64), 0),
            (Fraction(2**63, 3), 0), (Fraction(-(2**63) - 1, 2), 0),
        ]
        for value, tag in cases:
            with self.subTest(value=value):
                encoded, owner = _encode_input(value)
                self.assertEqual(encoded.kind, tag)
                disc = "bool" if isinstance(value, bool) else "float64"
                with r.machine() as m:
                    x = m.bool_var("x") if disc == "bool" else m.real_var("x")
                    m.add(x, dtype=r.bool if disc == "bool" else r.float64)
                    expected = float(Fraction(value)) if isinstance(value, str) else float(value)
                    self.assertEqual(m.apply(value), expected)

    def test_exact_cancellation(self):
        with r.machine() as m:
            x, y = m.real_var("x"), m.real_var("y")
            m.add(x - y, dtype=r.float64)
            for n in (2**53, 2**63, 2**64, 2**200):
                self.assertEqual(m.apply(n + 1, n), 1.0)
            self.assertEqual(m.apply(Fraction(2**100 + 1, 3), Fraction(2**100, 3)), 1 / 3)
        with r.machine() as m:
            x = m.real_var("x")
            m.add(x * r.real_lit(3) - r.real_lit(1), dtype=r.float64)
            self.assertEqual(m.apply(Fraction(1, 3)), 0.0)
            self.assertEqual(m.apply("1/3"), 0.0)
        # Exceeds Python's default 4300-digit int-to-string limit.
        huge = 10**5000
        for value in (huge, Fraction(huge, 3)):
            encoded, owner = _encode_input(value)
            self.assertEqual(encoded.kind, 0)
            self.assertTrue(owner.startswith(b"1" + b"0" * 5000))
        with r.machine() as m:
            x, y = m.real_var("x"), m.real_var("y")
            m.add(x / y, dtype=r.float64)
            self.assertEqual(m.apply(huge, huge), 1.0)

    def test_strings_and_errors(self):
        with r.machine() as m:
            x = m.real_var("x")
            m.add(x, dtype=r.float64)
            for text, expected in [("1.25", 1.25), ("1e-3", .001), ("1/3", 1/3)]:
                self.assertEqual(m.apply(text), expected)
            for text in ("bad", "1/0", "☃"):
                with self.assertRaises(r.MisuseError):
                    m.apply(text)
            with self.assertRaises(ValueError):
                m.apply("1\0garbage")
            for value in (object(), 1j, Decimal("1"), None):
                with self.assertRaisesRegex(TypeError, "'x'"):
                    m.apply(value)
        # The low-level encoder preserves raw text.
        encoded, owner = _encode_input("true")
        self.assertEqual(encoded.value.text, b"true")

    def test_shared_numeric_parser(self):
        for value in ("-0/1", "0/-2", "-0/-1", " -0.0 ", "12.5e-01",
                      "+.25", "5.", ".00", "-.00e10000001", " 1 / -3 ", "0.1", "-0",
                      "9" * 5000 + "/" + "9" * 5000, "1e10000000", "-1.00e-10000000"):
            with self.subTest(value=value), r.machine() as m:
                x = m.real_var("x")
                m.add(x, dtype=r.float64)
                m.add(r.real_lit(value), dtype=r.float64)
                runtime, literal = m.apply(value)
                self.assertEqual(runtime.hex(), literal.hex())

    def test_unused_numeric_text_is_not_parsed(self):
        with r.machine() as m:
            x, y = m.real_vars("x", "y")
            m.add(x, dtype=r.float64)
            self.assertEqual(m.apply(1, "1/0"), 1.)
            m.add(y, dtype=r.float64)
            with self.assertRaises(r.MisuseError):
                m.apply(1, "1/0")

    def test_invalid_numeric_text(self):
        with r.machine() as m:
            x = m.real_var("x")
            m.add(x, dtype=r.float64)
            for value in ("1e10000001", "1.00e10000001", "-1e-10000001",
                          "", "bad", "1/0", "-0/0", "1 2", "1 2/3", "1@3", "1e 2",
                          "1_000", "1.2_3", "1e1_0", "1_0/2", "1/2_0",
                          "_1", "1_", "1__2", "+_1", "1_.0", "1._0", "1_e2",
                          "1e_2", "1e+_2", "1_e_+_2", "_N_a_N_", "I_nf",
                          "NaN0", "NaN123", "nan1_2", "-NaN٥", "sNaN", "nan(123)",
                          "١٢.٣"):
                with self.subTest(value=value):
                    expr = r.real_lit(value)
                    with self.assertRaises(ValueError):
                        m.add(expr, dtype=r.float64)
                    with self.assertRaises(r.MisuseError):
                        m.apply(value)
            self.assertEqual(m.apply("1/3"), 1/3)

    def test_boolean_validation(self):
        with r.machine() as m:
            a, b, c = m.bool_var("a"), m.bool_var("b"), m.bool_var("c")
            m.add((a & b) | ~c, dtype=r.bool)
            self.assertEqual(m.input_types, dict(a="bool", b="bool", c="bool"))
            self.assertTrue(m.apply(True, True, False))
            for point in ((1., 1., 0.), (True, 1, False)):
                with self.assertRaises(TypeError):
                    m.apply(*point)
        with r.machine() as m:
            x = m.bool_var("x")
            m.add(x, dtype=r.bool)
            self.assertFalse(m.apply(False))
            with self.assertRaises(TypeError):
                m.apply(0.)
        with r.machine() as m:
            x = m.real_var("x")
            m.add(x + r.real_lit(1), dtype=r.float64)
            for value in (True, False, "true", "false", " True ", " FALSE "):
                with self.subTest(value=value), self.assertRaisesRegex(ValueError, "'x'"):
                    m.apply(value)
            self.assertEqual(m.apply(0), 1.)
            self.assertEqual(m.apply(1), 2.)
        with self.assertRaises(TypeError):
            ~x

    def test_mixed_and_output_shapes(self):
        with r.machine() as m:
            x, y = m.real_var("x"), m.real_var("y")
            flag, z = m.bool_var("flag"), m.real_var("z")
            m.add(flag.ite(x + y, z), dtype=r.float64)
            m.add(x < y, dtype=r.bool)
            self.assertEqual(m.apply(Fraction(1, 2), 2., True, "9"), (2.5, True))
        with r.machine() as m:
            x, y = m.real_var("x"), m.real_var("y")
            m.add(x + y, dtype=r.float64)
            m.add(x < y, dtype=r.bool)
            self.assertEqual(m.apply(1., 2.), (3., True))
            self.assertEqual(m.apply(1, 2), (3., True))
            with self.assertRaises(ValueError):
                m.apply(1)
        with self.assertRaises(RuntimeError):
            m.apply(1, 2)
        with r.machine() as m:
            m.add(r.real_lit(1), dtype=r.float64)
            self.assertEqual(m.apply(), 1.)


class PointerInputTest(unittest.TestCase):
    def test_ctypes_pointer_is_rejected(self):
        with r.machine() as machine:
            x = machine.real_var("x")
            machine.add(x, dtype=r.float64)
            with self.assertRaises(TypeError):
                machine.apply(C.c_void_p(1))


if __name__ == "__main__":
    unittest.main()
