import os
import sys
import unittest

PY_SRC = os.path.abspath(os.path.join(os.path.dirname(__file__), ".."))
if PY_SRC not in sys.path:
    sys.path.insert(0, PY_SRC)

from emit.elixir.helpers import map_argtype_to_guard_elixir
from emit.erlang.helpers import map_argtype_to_guard_erlang


class MatShapeGuardTests(unittest.TestCase):
    def test_elixir_matshape_guard_accepts_list_and_struct(self):
        guard = map_argtype_to_guard_elixir("shape", "MatShape")
        self.assertEqual(guard, "(is_list(shape) or is_struct(shape, Evision.MatShape))")

    def test_erlang_matshape_guard_accepts_list_and_record(self):
        guard = map_argtype_to_guard_erlang("Shape", "MatShape")
        self.assertEqual(
            guard,
            "(is_list(Shape) orelse (is_tuple(Shape) andalso (element(1, Shape) == evision_matshape)))",
        )


if __name__ == "__main__":
    unittest.main()
