import copy
import gc
import math
import operator
import unittest
from dataclasses import FrozenInstanceError, replace
from decimal import Decimal
from fractions import Fraction
from unittest.mock import patch

import rival as r
from rival import _ffi as ffi


class MachineTest(unittest.TestCase):
    def test_compile_rejects_unsupported_literal_type(self):
        from rival._expressions import _expression

        literal = _expression("literal", "real", value=Decimal("0.1"))
        with r.machine() as machine:
            with self.assertRaisesRegex(TypeError, "Unsupported literal type: Decimal"):
                machine.add(literal, dtype=r.float64)

    def test_float64_rounds_to_nearest_even(self):
        with r.machine() as machine:
            x = machine.real_var("x")
            machine.add(x, dtype=r.float64)
            half_ulp = Fraction(1, 2**53)
            self.assertEqual(machine.apply(1 + half_ulp), 1.0)
            self.assertEqual(machine.apply(1 + 3 * half_ulp), 1.0 + 2**-51)

    def test_mixed_output_types(self):
        with r.machine() as machine:
            x, y, enabled = machine.real_var("x"), machine.real_var("y"), machine.bool_var("enabled")
            machine.add(enabled.ite(x + y, x), dtype=r.float64)
            machine.add(x > y, dtype=r.bool)
            self.assertEqual(machine.apply(2, 3, True), (5., False))
            self.assertEqual(machine.variables, ("x", "y", "enabled"))
            self.assertEqual(machine.dtypes, (r.float64, r.bool))

    def test_copying_a_machine_is_unsupported(self):
        with r.machine() as machine:
            x = machine.real_var("x")
            machine.add(x, dtype=r.float64)
            for copier in (copy.copy, copy.deepcopy):
                with self.assertRaisesRegex(TypeError, "cannot be copied"):
                    copier(machine)
                self.assertEqual(machine.apply(3), 3.0)

    def test_empty_and_closed_lifecycle(self):
        with patch.object(ffi, "machine_new", wraps=ffi.machine_new) as new:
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
        with patch.object(ffi, "machine_new", wraps=ffi.machine_new) as new, \
             patch.object(ffi, "machine_free", wraps=ffi.machine_free) as free:
            machine = r.machine()
            x = machine.real_var("x")
            machine.add(x + r.real_lit(1), dtype=r.float64)
            self.assertEqual(machine.apply(2), 3.)
            old_native_machine = machine._compiled._native_machine
            machine.add(r.ceil(r.sin(x)), dtype=r.float64)
            self.assertEqual(new.call_count, 2)
            free.assert_called_once_with(old_native_machine)
            self.assertEqual(machine.apply(2), (3., 1))
            machine.close()
            machine.close()
            self.assertEqual(free.call_count, 2)

    def test_failed_add_preserves_machine(self):
        with r.machine() as machine:
            x = machine.real_var("x")
            machine.add(x, dtype=r.float64)
            before = repr(machine)
            with patch.object(ffi, "machine_new", return_value=-3), \
                 patch.object(ffi, "builder_free", wraps=ffi.builder_free) as free_builder, \
                 patch.object(ffi, "options_free", wraps=ffi.options_free) as free_options:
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
            with patch.object(ffi, "machine_new", return_value=-3):
                with self.assertRaises(r.MisuseError):
                    machine.add(r.real_lit(1), dtype=r.float64)
            self.assertEqual(machine.output_count, 0)
            with self.assertRaisesRegex(RuntimeError, "no output expressions"):
                machine.apply()
            machine.add(r.real_lit(2), dtype=r.float64)
            self.assertEqual(machine.apply(), 2.)

    def test_garbage_collection_frees_native_handle(self):
        with patch.object(ffi, "machine_free", wraps=ffi.machine_free) as free:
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
            with patch.object(ffi, "machine_new", return_value=-3):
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
            for expr in (42, "x", True):
                with self.assertRaises(TypeError):
                    machine.add(expr, dtype=r.float64)
            with self.assertRaises(TypeError):
                machine.add(x)
            self.assertEqual(machine.output_count, 0)

    def test_profiling_labels_precision_adjustments(self):
        with r.machine() as machine:
            x = machine.real_var("x")
            machine.add(x > r.real_lit(1), dtype=r.bool)
            machine.profiling_enabled = True
            # Distinguishing this input from 1 requires another iteration.
            self.assertTrue(machine.apply(1 + Fraction(1, 2**300)))
            names = [record["instruction"] for record in machine.profiling_info]
            self.assertIn("adjust", names)
            self.assertIn("Gt", names)

    def test_initialization_failure_frees_new_machine(self):
        with r.machine() as machine:
            x = machine.real_var("x")
            machine.add(x, dtype=r.float64)
            for step in ("instruction_names", "set_profiling"):
                with self.subTest(step=step), patch.object(ffi, step, return_value=-3), \
                     patch.object(ffi, "machine_free", wraps=ffi.machine_free) as free:
                    with self.assertRaises(r.MisuseError):
                        machine.add(r.sin(x), dtype=r.float64)
                    free.assert_called_once()
                    self.assertEqual(machine.apply(2), 2.0)

    def test_profiling_reuses_storage_and_names(self):
        with r.machine(profile_capacity=1) as machine, \
             patch.object(ffi, "instruction_names", wraps=ffi.instruction_names) as names, \
             patch.object(ffi, "profiler_executions", wraps=ffi.profiler_executions) as read:
            machine.add(r.sin(machine.real_var("x")), dtype=r.float64)
            machine.profiling_enabled = True
            machine.apply(2)
            names.assert_called_once()
            self.assertEqual(len(machine._compiled._records), 1)
            snapshot = machine.profiling_info
            machine.reset_profiling()
            self.assertEqual(machine.profiling_info, [])
            self.assertEqual(len(snapshot), 1)
            names.assert_called_once()
            self.assertEqual(read.call_count, 2)
            self.assertIs(read.call_args_list[0].args[1], read.call_args_list[1].args[1])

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
                        dtype=r.float64)
            machine.add(r.ceil(r.sin(x)), dtype=r.float64)
            self.assertEqual(machine.apply(2, True), (math.inf, 1))
            self.assertEqual(machine.apply(2, False), (1., 1))
            self.assertIn("1e400", repr(machine))
            self.assertIn("dtype=r.float64", repr(machine))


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

    def test_expression_construction_is_internal(self):
        with r.machine() as machine:
            x = machine.real_var("x")
            self.assertIsInstance(x, r.Expression)
            with self.assertRaises(TypeError):
                r.Expression()
            with self.assertRaises(TypeError):
                r.Expression("literal", "bool", _value=2)
            with self.assertRaises(TypeError):
                r.Expression("neg", "real", (x,))
            with self.assertRaises(TypeError):
                replace(x, _owner=None)

    def test_failed_reinitialization_preserves_expression(self):
        with r.machine() as first, r.machine() as second:
            x = first.real_var("x")
            with self.assertRaises(TypeError):
                x.__init__("literal", "real", _value=7)
            self.assertEqual(first.variables, ("x",))
            first.add(x, dtype=r.float64)
            self.assertEqual(first.apply(3), 3.0)
            with self.assertRaisesRegex(ValueError, "different machine"):
                second.add(x, dtype=r.float64)

    def test_expression_copies_preserve_ownership(self):
        with r.machine() as first, r.machine() as second:
            x = first.real_var("x")
            other = second.real_var("x")
            expr = x + r.real_lit(1)
            for copier in (copy.copy, copy.deepcopy):
                self.assertIs(copier(x), x)
                self.assertIs(copier(expr), expr)
                first.add(copier(expr) + x, dtype=r.float64)
                with self.assertRaisesRegex(ValueError, "different machine"):
                    copier(expr) + other
            self.assertEqual(first.apply(2), (5., 5.))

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

    def test_text_literals(self):
        with r.machine() as machine:
            for text in ("1/3", " .125E+1 ", "-12.50e-2", "+2", "1/-2"):
                machine.add(r.real_lit(text), dtype=r.float64)
            for text in ("bad", "1/0", "1/2/3", "1e", "1..2", "1 2", "1/2 3"):
                with self.assertRaises(ValueError):
                    machine.add(r.real_lit(text), dtype=r.float64)
            self.assertEqual(machine.apply(), (1/3, 1.25, -0.125, 2., -0.5))

    def test_nan_literals(self):
        for value in ("NaN", "+nan", "-NAN", math.nan):
            with self.subTest(value=value), r.machine() as machine:
                machine.add(r.real_lit(value), dtype=r.float64)
                with self.assertRaises(r.InvalidInputError):
                    machine.apply()

    def test_signed_fraction_zero(self):
        for text, expected in (("0/1", 0.), ("-0/1", -0.), ("+0 / -3", -0.),
                               ("-0/-1", 0.), (" -00 / +2 ", -0.)):
            with self.subTest(text=text), r.machine() as machine:
                machine.add(r.real_lit(text), dtype=r.float64)
                self.assertEqual(machine.apply().hex(), expected.hex())

    def test_negative_zero_literals(self):
        with r.machine() as machine:
            for value in (-0.0, "-0", "-0.0"):
                machine.add(r.real_lit(value), dtype=r.float64)
            for result in machine.apply():
                self.assertEqual(result, 0.)
                self.assertEqual(math.copysign(1., result), -1.)

    def test_exact_literals(self):
        with r.machine() as machine:
            machine.add(r.real_lit("0.1") * r.real_lit(10) - r.real_lit(1), dtype=r.float64)
            machine.add(r.real_lit(0.1) - r.real_lit("0.1"), dtype=r.float64)
            machine.add(r.real_lit(Fraction(1, 3)) * r.real_lit(3), dtype=r.float64)
            machine.add(r.real_lit("1/3") * r.real_lit(3), dtype=r.float64)
            huge = 10**5000
            machine.add(r.real_lit(huge) / r.real_lit(huge), dtype=r.float64)
            results = machine.apply()
            self.assertEqual(results[0], 0.)
            self.assertEqual(results[1], float(Fraction(0.1) - Fraction(1, 10)))
            self.assertEqual(results[2:], (1., 1., 1.))
        for value in (True, None, object(), 1j, Decimal("0.1")):
            with self.assertRaises(TypeError):
                r.real_lit(value)
        with self.assertRaises(ValueError):
            r.real_lit("1\0bad")
        for value in (1, 0, "True", None):
            with self.assertRaises(TypeError):
                r.bool_lit(value)

    def test_arithmetic_and_python_functions(self):
        with r.machine() as machine:
            x, y = machine.real_var("x"), machine.real_var("y")
            expressions = (+x, -x, r.abs(x), abs(x), x + y, x - y, x * y, x / y,
                           r.pow(x, y), x ** y, pow(x, y),
                           r.round(x), r.floor(x), r.ceil(x), r.trunc(x))
            for expression in expressions:
                machine.add(expression, dtype=r.float64)
            self.assertEqual(machine.apply(-2.5, 2),
                             (-2.5, 2.5, 2.5, 2.5, -.5, -4.5, -5., -1.25,
                              6.25, 6.25, 6.25, -2., -3., -2., -2.))
            for action in (lambda: x ** 2, lambda: 2 ** x,
                           lambda: pow(x, y, r.real_lit(3)),
                           lambda: abs(r.bool_lit(True))):
                with self.assertRaises(TypeError):
                    action()
            with self.assertRaises(TypeError):
                round(x)
            with self.assertRaises(TypeError):
                round(x, 2)
            with self.assertRaises(TypeError):
                r.round(x, 2)
            self.assertFalse(hasattr(r, "fabs"))
            with self.assertRaises(TypeError):
                math.sin(x)

    def test_operator_order_and_display(self):
        with r.machine() as machine:
            x, y = machine.real_vars("x", "y")
            expressions = (x - y, x / y, x ** y)
            self.assertEqual([repr(expr) for expr in expressions],
                             ["(x - y)", "(x / y)", "pow(x, y)"])
            for expr in expressions:
                machine.add(expr, dtype=r.float64)
            self.assertEqual(machine.apply(3, 2), (1., 1.5, 9.))

    def test_assert_expression(self):
        with r.machine() as machine:
            x = machine.real_var("x")
            with self.assertRaises(TypeError):
                r.assert_(x)
            machine.add(r.assert_(x > r.real_lit(0)), dtype=r.bool)
            self.assertIs(machine.apply(1), True)
            with self.assertRaises(r.InvalidInputError):
                machine.apply(0)

    def test_error_accepts_boolean_and_real_expressions(self):
        with r.machine() as machine:
            b = machine.bool_var("b")
            x = machine.real_var("x")
            machine.add(r.error(r.assert_(b)), dtype=r.bool)
            machine.add(r.error(r.sqrt(x)), dtype=r.bool)
            self.assertEqual(machine.apply(False, 1), (True, False))
            self.assertEqual(machine.apply(True, -1), (False, True))

    def test_trig_units(self):
        with r.machine() as machine:
            x = machine.real_var("x")
            for op in (r.sinu, r.cosu, r.tanu):
                for u in (True, 360.0, x):
                    with self.assertRaises(TypeError):
                        op(u, x)
                for u in (0, -1, 2**32):
                    with self.assertRaises(ValueError):
                        op(u, x)
                with self.assertRaises(TypeError):
                    op(360, r.bool_lit(True))
                machine.add(op(360, x), dtype=r.float64)
            self.assertIn("sinu(360, x)", repr(machine))
            self.assertEqual(machine.apply(0), (0., 1., 0.))
            self.assertEqual(machine.apply(45), (math.sqrt(0.5), math.sqrt(0.5), 1.))

    def test_explicit_remainder_operations(self):
        with r.machine() as machine:
            x, y = machine.real_vars("x", "y")
            for operation in (operator.floordiv, operator.mod):
                with self.assertRaises(TypeError):
                    operation(x, y)
            machine.add(r.fmod(x, y), dtype=r.float64)
            machine.add(r.remainder(x, y), dtype=r.float64)
            self.assertEqual(machine.apply(-7, 2), (-1.0, 1.0))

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

    def test_round_ties_to_even(self):
        with r.machine() as machine:
            x = machine.real_var("x")
            machine.add(r.round(x), dtype=r.float64)
            for value, expected in (("0.5", 0), ("1.5", 2), ("2.5", 2),
                                    ("-0.5", 0), ("-1.5", -2), ("-2.5", -2)):
                with self.subTest(value=value):
                    self.assertEqual(machine.apply(value), expected)
            with self.assertRaises(TypeError):
                r.round(r.bool_lit(True))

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


if __name__ == "__main__":
    unittest.main()
