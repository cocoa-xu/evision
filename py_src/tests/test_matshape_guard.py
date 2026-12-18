import os
import sys
import tempfile
import unittest

PY_SRC = os.path.abspath(os.path.join(os.path.dirname(__file__), ".."))
if PY_SRC not in sys.path:
    sys.path.insert(0, PY_SRC)

import hdr_parser
from emit.elixir.helpers import map_argtype_to_guard_elixir
from emit.erlang.helpers import map_argtype_to_guard_erlang
from pipeline import Pipeline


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

    def test_matshape_methods_accept_list_as_self(self):
        header = """
namespace cv {
struct CV_EXPORTS_W_SIMPLE MatShape
{
    CV_WRAP MatShape squeeze() const;
    CV_WRAP void clear();
};
}
"""
        with tempfile.TemporaryDirectory() as tmp:
            hdr_path = os.path.join(tmp, "matshape.hpp")
            with open(hdr_path, "wt", encoding="utf-8") as f:
                f.write(header)

            gen = Pipeline(["core"], ["elixir", "erlang"])
            gen.current_module = "core"
            parser = hdr_parser.CppHeaderParser()
            gen.parser = parser
            for decl in parser.parse(hdr_path):
                name = decl[0]
                if name.startswith("class ") or name.startswith("struct "):
                    gen.add_class(name.split(" ")[0], name.split(" ", 1)[1], decl)
                elif not name.startswith("const ") and not name.startswith("enum "):
                    gen.add_func(decl)

            ci = gen.classes["MatShape"]
            squeeze_code = ci.methods["squeeze"].gen_code(gen)
            self.assertIn('evision_to_safe(env, self, _self_owned_, ArgInfo("self", 0))', squeeze_code)

            clear_code = ci.methods["clear"].gen_code(gen)
            self.assertIn("if (_self_from_value_)", clear_code)
            self.assertIn("return evision_from(env, *_self_);", clear_code)


if __name__ == "__main__":
    unittest.main()
