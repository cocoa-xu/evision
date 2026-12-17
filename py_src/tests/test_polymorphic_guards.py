import os
import sys
import unittest

PY_SRC = os.path.abspath(os.path.join(os.path.dirname(__file__), ".."))
if PY_SRC not in sys.path:
    sys.path.insert(0, PY_SRC)

from emit.elixir.helpers import map_argtype_to_guard_elixir
from emit.erlang.helpers import map_argtype_to_guard_erlang


class PolymorphicGuardTests(unittest.TestCase):
    def test_elixir_polymorphic_base_guards_allow_subclasses(self):
        self.assertEqual(map_argtype_to_guard_elixir("detector", "Feature2D"), "")
        self.assertEqual(map_argtype_to_guard_elixir("matcher", "DescriptorMatcher"), "")

    def test_erlang_polymorphic_base_guards_allow_subclasses(self):
        self.assertEqual(map_argtype_to_guard_erlang("Detector", "Feature2D"), "")
        self.assertEqual(map_argtype_to_guard_erlang("Matcher", "DescriptorMatcher"), "")


if __name__ == "__main__":
    unittest.main()
