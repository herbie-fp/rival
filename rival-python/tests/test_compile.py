import gc
import math
import operator
import unittest
from dataclasses import FrozenInstanceError
from decimal import Decimal, InvalidOperation, localcontext
from fractions import Fraction
from unittest.mock import patch

import rival as r
from rival import _rival as binding


class MachineTest(unittest.TestCase):
    def test_dtype_configuration(self):
        upwards = r.float64(rnd=r.up)
        downwards = upwards(rnd=r.down)
        with r.machine() as machine:
            x = machine.real_var("x")
            machine.add(x, dtype=upwards)
            machine.add(x, dtype=downwards)
            machine.add(x, dtype=r.float64)
            machine.add(x > r.real_lit(0), dtype=r.bool)
            self.assertEqual(machine.apply("1.2"), (1.2000000000000002, 1.2, 1.2, True))
            self.assertEqual(machine.dtypes,
                             (upwards, downwards, r.float64, r.bool))
            self.assertEqual(machine.roundings, (r.up, r.down, r.nearest, None))
        self.assertIs(upwards.rnd, r.up)
        self.assertIs(r.float64.rnd, r.nearest)
        with self.assertRaises(FrozenInstanceError):
            upwards.rnd = r.down
        for rnd in ("nearest", "bad", None, 1):
            with self.assertRaises(TypeError):
                r.float64(rnd=rnd)

    def test_float64_rounding_modes_reach_python_result(self):
        modes = (r.nearest, r.up, r.down, r.toward_zero, r.away_zero)
        with r.machine() as machine:
            x = machine.real_var("x")
            for mode in modes:
                machine.add(x, dtype=r.float64(rnd=mode))
            positive = machine.apply(Fraction(1, 3))
            negative = machine.apply(Fraction(-1, 3))
        nearest = float(Fraction(1, 3))
        above = math.nextafter(nearest, math.inf)
        below = math.nextafter(nearest, -math.inf)
        self.assertEqual(positive, (nearest, above, nearest, nearest, above))
        self.assertEqual(negative, (-nearest, -nearest, -above, -nearest, -above))

    def test_defaults_and_explicit_rounding(self):
        with r.machine() as machine:
            x, y, enabled = machine.real_var("x"), machine.real_var("y"), machine.bool_var("enabled")
            machine.add(enabled.ite(x + y, x), dtype=r.float64)
            machine.add(x > y, dtype=r.bool)
            self.assertEqual(machine.apply(2, 3, True), (5., False))
            self.assertEqual(machine.variables, ("x", "y", "enabled"))
            self.assertEqual(machine.discs, ("float64", "bool"))
            self.assertEqual(machine.roundings, (r.nearest, None))

    def test_empty_and_closed_lifecycle(self):
        with patch.object(binding, "_machine_new", wraps=binding._machine_new) as new:
            with r.machine() as machine:
                machine.real_var("x")
                machine.profiling_enabled = True
                self.assertEqual(machine.profiling_info, [])
                machine.reset_profiling()
                new.assert_not_called()
                with self.assertRaisesRegex(RuntimeError, "no output expressions"):
                    machine.apply(1)
            machine.close()
            for action in (lambda: machine.apply(1), lambda: machine.real_var("z"),
                           lambda: machine.add(r.real_lit(1), dtype=r.float64),
                           lambda: machine.__enter__(), lambda: machine.profiling_info):
                with self.assertRaisesRegex(RuntimeError, "closed"):
                    action()

    def test_recompile_and_cleanup(self):
        with patch.object(binding, "_machine_new", wraps=binding._machine_new) as new, \
             patch.object(binding, "_machine_free", wraps=binding._machine_free) as free:
            machine = r.machine()
            x = machine.real_var("x")
            machine.add(x + r.real_lit(1), dtype=r.float64)
            self.assertEqual(machine.apply(2), 3.)
            old_handle = machine._compiled._handle
            machine.add(r.ceil(r.sin(x)), dtype=r.float64(rnd=r.up))
            self.assertEqual(new.call_count, 2)
            free.assert_called_once_with(old_handle)
            self.assertEqual(machine.apply(2), (3., 1))
            machine.close()
            machine.close()
            self.assertEqual(free.call_count, 2)

    def test_failed_add_preserves_machine(self):
        with r.machine() as machine:
            x = machine.real_var("x")
            machine.add(x, dtype=r.float64)
            before = repr(machine)
            with patch.object(binding, "_machine_new", return_value=-3), \
                 patch.object(binding, "_builder_free", wraps=binding._builder_free) as free_builder, \
                 patch.object(binding, "_options_free", wraps=binding._options_free) as free_options:
                with self.assertRaises(r.MisuseError):
                    machine.add(x + r.real_lit(1), dtype=r.float64)
                free_builder.assert_called_once()
                free_options.assert_called_once()
            self.assertEqual(repr(machine), before)
            self.assertEqual(machine.apply(2), 2.)
            with self.assertRaises(TypeError):
                machine.add(x, dtype=r.bool)
            self.assertEqual(machine.output_count, 1)

    def test_failed_first_add_remains_empty(self):
        with r.machine() as machine:
            with patch.object(binding, "_machine_new", return_value=-3):
                with self.assertRaises(r.MisuseError):
                    machine.add(r.real_lit(1), dtype=r.float64)
            self.assertEqual(machine.output_count, 0)
            with self.assertRaisesRegex(RuntimeError, "no output expressions"):
                machine.apply()
            machine.add(r.real_lit(2), dtype=r.float64)
            self.assertEqual(machine.apply(), 2.)

    def test_garbage_collection_frees_native_handle(self):
        with patch.object(binding, "_machine_free", wraps=binding._machine_free) as free:
            machine = r.machine()
            x = machine.real_var("x")
            machine.add(x, dtype=r.float64)
            del machine
            gc.collect()
            free.assert_called_once()

    def test_variable_additions_and_order(self):
        with r.machine() as machine:
            x = machine.real_var("x")
            machine.add(x, dtype=r.float64)
            with patch.object(binding, "_machine_new", return_value=-3):
                with self.assertRaises(r.MisuseError):
                    machine.bool_var("failed")
            self.assertEqual(machine.variables, ("x",))
            self.assertEqual(machine.apply(2), 2.)
            y = machine.real_var("y")
            self.assertEqual(machine.apply(2, 7), 2.)
            machine.add(x - y, dtype=r.float64)
            self.assertEqual(machine.apply(2, 7), (2., -5.))
            with self.assertRaises(TypeError):
                machine.apply(x=2, y=7)
            with self.assertRaises(ValueError):
                machine.apply(2)

    def test_unused_variables_remain_required(self):
        with r.machine() as machine:
            machine.bool_var("unused")
            machine.add(r.real_lit(1), dtype=r.float64)
            self.assertEqual(machine.apply(True), 1.)
            with self.assertRaises(TypeError):
                machine.apply(1.)
            with self.assertRaises(ValueError):
                machine.apply()

    def test_invalid_specifications(self):
        for options in ({"max_precision": 0}, {"profile_capacity": -1},
                        {"max_precision": 2**32}):
            with self.assertRaises(ValueError):
                r.machine(**options)
        for options in ({"max_precision": True}, {"profile_capacity": 1.5}):
            with self.assertRaises(TypeError):
                r.machine(**options)
        with r.machine() as machine:
            for name in ("", "not valid", "if", "PI", "E", "INF", "NAN", 3):
                with self.subTest(name=name), self.assertRaises(ValueError):
                    machine.real_var(name)
            x = machine.real_var("x")
            with self.assertRaises(ValueError):
                machine.bool_var("x")
            for dtype in ("float", "float32", "real", "float64", None, float, int, bool):
                with self.assertRaises(TypeError):
                    machine.add(x, dtype=dtype)
            for rounding in ("nearest", "bad", "RNE"):
                with self.assertRaises(TypeError):
                    machine.add(x, dtype=r.float64(rnd=rounding))
            with self.assertRaises(ValueError):
                machine.add(r.bool_lit(True), dtype=r.bool(rnd=r.nearest))
            for expr in (42, "x", True):
                with self.assertRaises(TypeError):
                    machine.add(expr, dtype=r.float64)
            with self.assertRaises(TypeError):
                machine.add(x)
            self.assertEqual(machine.output_count, 0)

    def test_profiling_survives_recompilation_with_fresh_history(self):
        with r.machine() as machine:
            machine.profiling_enabled = True
            x = machine.real_var("x")
            machine.add(r.sin(x), dtype=r.float64)
            machine.apply(2)
            self.assertTrue(machine.profiling_info)
            machine.add(r.cos(x), dtype=r.float64)
            self.assertTrue(machine.profiling_enabled)
            self.assertEqual(machine.profiling_info, [])
            machine.apply(2)
            self.assertTrue(machine.profiling_info)
            machine.reset_profiling()
            self.assertEqual(machine.profiling_info, [])

    def test_example_and_repr(self):
        with r.machine() as machine:
            x, y = machine.real_var("x"), machine.bool_var("y")
            self.assertIn("x: real", repr(machine))
            self.assertIn("y: bool", repr(machine))
            machine.add(y.ite(x + r.real_lit("1e400"), r.real_lit(1)),
                        dtype=r.float64(rnd=r.nearest))
            machine.add(r.ceil(r.sin(x)), dtype=r.float64(rnd=r.up))
            self.assertEqual(machine.apply(2, True), (math.inf, 1))
            self.assertEqual(machine.apply(2, False), (1., 1))
            self.assertIn("1e400", repr(machine))
            self.assertIn("dtype=r.float64(rnd=r.up)", repr(machine))


class ExpressionTest(unittest.TestCase):
    def test_explicit_literals_and_types(self):
        with r.machine() as machine:
            x, b = machine.real_var("x"), machine.bool_var("b")
            for value in (1, 1., True, "1", Fraction(1, 3)):
                for op in (operator.add, operator.sub, operator.mul, operator.truediv,
                           operator.pow, operator.eq, operator.lt):
                    with self.subTest(value=value, op=op), self.assertRaises(TypeError):
                        op(x, value)
                    with self.subTest(value=value, reverse=op), self.assertRaises(TypeError):
                        op(value, x)
            for action in (lambda: x + b, lambda: ~x, lambda: r.sin(b),
                           lambda: x & x, lambda: b < b,
                           lambda: b.ite(x, b), lambda: x.ite(x, x),
                           lambda: r.sin(1), lambda: r.sin(x, x)):
                with self.assertRaises(TypeError):
                    action()
            with self.assertRaises(FrozenInstanceError):
                x.type = "bool"

    def test_python_truth_operations_raise(self):
        with r.machine() as machine:
            x, y, z = (machine.real_var(name) for name in ("x", "y", "z"))
            a, b = machine.bool_var("a"), machine.bool_var("b")
            for action in (lambda: bool(x), lambda: bool(a), lambda: x < y < z,
                           lambda: a and b, lambda: a or b, lambda: not a,
                           lambda: x if a else y):
                with self.assertRaisesRegex(TypeError, "truth value"):
                    action()

    def test_ownership_and_reusable_constants(self):
        with r.machine() as first, r.machine() as second:
            x, other_x = first.real_var("x"), second.real_var("x")
            flag = second.bool_var("flag")
            for action in (lambda: x + other_x, lambda: x == other_x,
                           lambda: flag.ite(x, r.real_lit(1)),
                           lambda: first.add(r.sin(other_x), dtype=r.float64)):
                with self.assertRaisesRegex(ValueError, "different machine"):
                    action()
            constant = r.sin(r.real_lit(1))
            first.add(x + constant, dtype=r.float64)
            second.add(other_x + constant, dtype=r.float64)
            self.assertEqual(first.apply(2), second.apply(2, True))

    def test_text_literals_ignore_decimal_context(self):
        with localcontext() as ctx, r.machine() as machine:
            ctx.traps[InvalidOperation] = False
            ctx.clear_flags()
            for text in ("1/3", " .125E+1 ", "-12.50e-2", "+2", "1/-2"):
                machine.add(r.real_lit(text), dtype=r.float64)
            for text in ("bad", "1/0", "1/2/3", "1e", "1..2", "1 2", "1/2 3"):
                with self.assertRaises(ValueError):
                    r.real_lit(text)
            self.assertFalse(ctx.flags[InvalidOperation])
            self.assertEqual(machine.apply(), (1/3, 1.25, -0.125, 2., -0.5))

    def test_decimal_digit_separators(self):
        for text in ("_1", "1_", "1__2", "+_1", "1_.0", "1._0", "1_e2",
                     "1e_2", "1e+_2", "1_e_+_2", "_N_a_N_", "I_nf"):
            with self.subTest(text=text), self.assertRaises(ValueError):
                r.real_lit(text)
        with r.machine() as machine:
            machine.add(r.real_lit(" -1_2.5_0e+0_1 "), dtype=r.float64)
            self.assertEqual(machine.apply(), -125.0)

    def test_nan_literals(self):
        for value in ("NaN", "+nan", "-NAN", Decimal("NaN"), math.nan):
            self.assertIs(r.real_lit(value), r.NAN)
        for value in ("NaN0", "NaN123", "nan1_2", "-NaN٥", "sNaN",
                      Decimal("NaN123"), Decimal("sNaN")):
            with self.subTest(value=value), self.assertRaises(ValueError):
                r.real_lit(value)

    def test_signed_fraction_zero(self):
        for text, expected in (("0/1", 0.), ("-0/1", -0.), ("+0 / -3", -0.),
                               ("-0/-1", 0.), (" -0_0 / +2 ", -0.)):
            with self.subTest(text=text), r.machine() as machine:
                machine.add(r.real_lit(text), dtype=r.float64)
                self.assertEqual(machine.apply().hex(), expected.hex())
        with self.assertRaises(ValueError):
            r.real_lit("-0/0")

    def test_negative_zero_literals(self):
        with r.machine() as machine:
            for value in (-0.0, "-0", "-0.0", Decimal("-0.00")):
                machine.add(r.real_lit(value), dtype=r.float64)
            for result in machine.apply():
                self.assertEqual(result, 0.)
                self.assertEqual(math.copysign(1., result), -1.)

    def test_exact_literals(self):
        with r.machine() as machine:
            machine.add(r.real_lit("0.1") * r.real_lit(10) - r.real_lit(1), dtype=r.float64)
            machine.add(r.real_lit(0.1) - r.real_lit("0.1"), dtype=r.float64)
            machine.add(r.real_lit(Fraction(1, 3)) * r.real_lit(3), dtype=r.float64)
            machine.add(r.real_lit(Decimal("0.1")) * r.real_lit(10), dtype=r.float64)
            machine.add(r.real_lit("1/3") * r.real_lit(3), dtype=r.float64)
            huge = 10**5000
            machine.add(r.real_lit(huge) / r.real_lit(huge), dtype=r.float64)
            results = machine.apply()
            self.assertEqual(results[0], 0.)
            self.assertEqual(results[1], float(Fraction(0.1) - Fraction(1, 10)))
            self.assertEqual(results[2:], (1., 1., 1., 1.))
        for value in (True, None, object(), 1j):
            with self.assertRaises(TypeError):
                r.real_lit(value)
        for value in ("", "1\0bad"):
            with self.assertRaises(ValueError):
                r.real_lit(value)
        for value in (1, 0, "True", None):
            with self.assertRaises(TypeError):
                r.bool_lit(value)

    def test_arithmetic_and_python_functions(self):
        with r.machine() as machine:
            x, y = machine.real_var("x"), machine.real_var("y")
            expressions = (+x, -x, r.abs(x), abs(x), x + y, x - y, x * y, x / y,
                           r.pow(x, y), x ** y, pow(x, y),
                           r.round(x), round(x), r.floor(x), r.ceil(x), r.trunc(x))
            for expression in expressions:
                machine.add(expression, dtype=r.float64)
            self.assertEqual(machine.apply(-2.5, 2),
                             (-2.5, 2.5, 2.5, 2.5, -.5, -4.5, -5., -1.25,
                              6.25, 6.25, 6.25, -2., -2., -3., -2., -2.))
            for action in (lambda: x ** 2, lambda: 2 ** x,
                           lambda: pow(x, y, r.real_lit(3)),
                           lambda: abs(r.bool_lit(True))):
                with self.assertRaises(TypeError):
                    action()
            with self.assertRaises(TypeError):
                round(x, 2)
            with self.assertRaises(TypeError):
                r.round(x, 2)
            self.assertFalse(hasattr(r, "fabs"))
            with self.assertRaises(TypeError):
                math.sin(x)

    def test_floor_division_and_modulo(self):
        with r.machine() as machine:
            x, y = machine.real_var("x"), machine.real_var("y")
            for expression in (x // y, x % y, r.floordiv(x, y), r.mod(x, y)):
                machine.add(expression, dtype=r.float64)
            cases = [(5, 2), (-5, 2), (5, -2), (-5, -2),
                     (4, 2), (-4, 2), (4, -2), (-4, -2), (0, 2), (0, -2),
                     (2**100 + 1, 2**100), (-(2**100 + 1), 2**100)]
            cases += [(Fraction(sign_x * 7, 3), Fraction(sign_y * 2, 3))
                      for sign_x in (-1, 1) for sign_y in (-1, 1)]
            for left, right in cases:
                with self.subTest(left=left, right=right):
                    quotient, remainder = divmod(left, right)
                    expected = (float(quotient), float(remainder))
                    self.assertEqual(machine.apply(left, right), expected * 2)
            with self.assertRaises(r.InvalidInputError):
                machine.apply(1, 0)
            for operation in (operator.floordiv, operator.mod):
                for value in (2, True, r.bool_lit(True)):
                    with self.assertRaises(TypeError):
                        operation(x, value)
                    with self.assertRaises(TypeError):
                        operation(value, x)
                with r.machine() as other:
                    with self.assertRaises(ValueError):
                        operation(x, other.real_var("x"))

    def test_iadd_preserves_existing_expressions(self):
        with r.machine() as machine:
            x = machine.real_var("x")
            original = x
            reused = x * r.real_lit(2)
            machine.add(x, dtype=r.float64)
            x += r.real_lit(3)
            self.assertIsNot(x, original)
            machine.add(x, dtype=r.float64)
            machine.add(reused, dtype=r.float64)
            self.assertEqual(machine.apply(4), (4., 7., 8.))
            before = x
            with self.assertRaises(TypeError):
                x += 1
            self.assertIs(x, before)
            with r.machine() as other:
                with self.assertRaises(ValueError):
                    x += other.real_var("x")
            self.assertIs(x, before)

    def test_round_hook_ties_to_even(self):
        with r.machine() as machine:
            x = machine.real_var("x")
            machine.add(round(x), dtype=r.float64)
            for value, expected in (("0.5", 0), ("1.5", 2), ("2.5", 2),
                                    ("-0.5", 0), ("-1.5", -2), ("-2.5", -2)):
                with self.subTest(value=value):
                    self.assertEqual(machine.apply(value), expected)
            with self.assertRaises(TypeError):
                round(r.bool_lit(True))

    def test_boolean_operators_and_comparisons(self):
        with r.machine() as machine:
            a, b = machine.bool_var("a"), machine.bool_var("b")
            for expression in (a & b, a | b, a ^ b, ~a, a == b, a != b,
                               r.not_(a), r.and_(a, b), r.or_(a, b),
                               r.ite(a, b, r.bool_lit(True))):
                machine.add(expression, dtype=r.bool)
            self.assertEqual(machine.apply(True, False),
                             (False, True, True, False, False, True, False, False, True, False))
        with r.machine() as machine:
            x, y = machine.real_var("x"), machine.real_var("y")
            for expression in (x == y, x != y, x < y, x <= y, x > y, x >= y):
                machine.add(expression, dtype=r.bool)
            self.assertEqual(machine.apply(2, 3), (False, True, True, True, False, False))

    def test_library_functions_and_constants(self):
        cases = [
            (r.sin, (0,), 0), (r.cos, (0,), 1), (r.tan, (0,), 0),
            (r.sqrt, (4,), 2), (r.cbrt, (8,), 2), (r.pow2, (3,), 9),
            (r.exp, (0,), 1), (r.exp2, (3,), 8), (r.expm1, (0,), 0),
            (r.log, (1,), 0), (r.log2, (8,), 3), (r.log10, (100,), 2),
            (r.log1p, (0,), 0), (r.logb, (8,), 3),
            (r.asin, (0,), 0), (r.acos, (1,), 0), (r.atan, (0,), 0),
            (r.sinh, (0,), 0), (r.cosh, (0,), 1), (r.tanh, (0,), 0),
            (r.asinh, (0,), 0), (r.acosh, (1,), 0), (r.atanh, (0,), 0),
            (r.erf, (0,), 0), (r.erfc, (0,), 1), (r.lgamma, (1,), 0),
            (r.tgamma, (4,), 6), (r.hypot, (3, 4), 5),
            (r.fmin, (2, 3), 2), (r.fmax, (2, 3), 3), (r.fdim, (2, 3), 0),
            (r.copysign, (2, -1), -2), (r.fmod, (5, 2), 1),
            (r.remainder, (5, 2), 1), (r.atan2, (0, 1), 0),
            (r.fma, (2, 3, 1), 7), (r.abs, (-2,), 2), (r.rint, (2,), 2),
        ]
        for function, args, expected in cases:
            with self.subTest(function=function.__name__), r.machine() as machine:
                machine.add(function(*(r.real_lit(value) for value in args)), dtype=r.float64)
                self.assertEqual(machine.apply(), expected)
        with r.machine() as machine:
            machine.add(r.PI, dtype=r.float64)
            machine.add(r.E, dtype=r.float64)
            machine.add(r.real_lit("-inf"), dtype=r.float64)
            self.assertEqual(machine.apply(), (math.pi, math.e, -math.inf))


@unittest.skipUnless(hasattr(r, "Range") and hasattr(r.Machine, "apply_range"),
                     "Range/apply_range are not implemented in the current Python binding")
class RangeTest(unittest.TestCase):
    def test_apply_range_returns_typed_output_enclosures(self):
        with r.machine() as machine:
            x = machine.real_var("x")
            machine.add(x, dtype=r.float64)
            machine.add(x > r.real_lit(2), dtype=r.bool)
            real, boolean = machine.apply_range(r.Range("1.2", "3.8"))
            self.assertLessEqual(real.lower, 1.2)
            self.assertGreaterEqual(real.upper, 3.8)
            self.assertEqual(boolean, r.Range(False, True))

    def test_apply_range_single_output_and_validation(self):
        with r.machine() as machine:
            x = machine.bool_var("x")
            machine.add(x, dtype=r.bool)
            self.assertEqual(machine.apply_range((False, True)), r.Range(False, True))
            with self.assertRaises(TypeError):
                machine.apply_range(False)
        with r.machine() as machine:
            x = machine.real_var("x")
            machine.add(r.sqrt(x), dtype=r.float64)
            with self.assertRaises(r.InvalidInputError):
                machine.apply_range((-1, 1))


if __name__ == "__main__":
    unittest.main()
