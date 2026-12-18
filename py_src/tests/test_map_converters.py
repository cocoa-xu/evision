import os
import sys
import tempfile
import unittest

PY_SRC = os.path.abspath(os.path.join(os.path.dirname(__file__), ".."))
if PY_SRC not in sys.path:
    sys.path.insert(0, PY_SRC)

import hdr_parser
from pipeline import Pipeline


class MapConverterTests(unittest.TestCase):
    def _generate_from_header(self, header_src):
        with tempfile.TemporaryDirectory() as tmp:
            hdr_path = os.path.join(tmp, "sample.hpp")
            with open(hdr_path, "wt", encoding="utf-8") as f:
                f.write(header_src)

            gen = Pipeline(["imgproc"], ["elixir"])
            gen.current_module = "imgproc"
            parser = hdr_parser.CppHeaderParser()
            gen.parser = parser
            decls = parser.parse(hdr_path)
            for decl in decls:
                name = decl[0]
                if name.startswith("class ") or name.startswith("struct "):
                    gen.add_class(decl[0].split(" ")[0], name.split(" ", 1)[1], decl)
                elif not name.startswith("const ") and not name.startswith("enum "):
                    gen.add_func(decl)
            return gen

    def test_hdr_parser_keeps_cv_prop_with_ctor_initializer(self):
        header = """
namespace cv {
class CV_EXPORTS_W_PARAMS Filter2DParams
{
public:
    CV_PROP_RW int borderType = BORDER_DEFAULT;
    CV_PROP_RW Scalar borderValue = Scalar();
    CV_PROP_RW double scale = 1.;
};
}
"""
        with tempfile.TemporaryDirectory() as tmp:
            hdr_path = os.path.join(tmp, "filter2d.hpp")
            with open(hdr_path, "wt", encoding="utf-8") as f:
                f.write(header)
            decls = hdr_parser.CppHeaderParser().parse(hdr_path)
            cls = [d for d in decls if d[0] == "class cv.Filter2DParams"][0]
            prop_names = [p[1] for p in cls[3]]
            self.assertIn("borderValue", prop_names)
            self.assertIn("borderType", prop_names)
            self.assertIn("scale", prop_names)

    def test_map_converter_checks_map_and_not_wrapped_in_ptr(self):
        header = """
namespace cv {
class CV_EXPORTS_W_PARAMS Filter2DParams
{
public:
    CV_PROP_RW int borderType = BORDER_DEFAULT;
    CV_PROP_RW Scalar borderValue = Scalar();
    CV_PROP_RW double scale = 1.;
};
CV_EXPORTS_AS(filter2Dp) void filter2D(InputArray src, OutputArray dst, InputArray kernel,
                                       const Filter2DParams& params = Filter2DParams());
}
"""
        gen = self._generate_from_header(header)
        ci = gen.classes["Filter2DParams"]
        map_code = ci.gen_map_code(gen)
        self.assertIn("template<> bool evision_to(", map_code)
        self.assertIn("if (!enif_is_map(env, src))", map_code)
        self.assertIn('"borderValue"', map_code)

        fn_code = gen.namespaces["cv"].funcs["filter2Dp"].gen_code(gen)
        self.assertNotIn("Ptr<Filter2DParams>", fn_code)
        self.assertIn("Filter2DParams params;", fn_code)

    def test_hdr_parser_splits_cv_prop_with_shifts_comparisons_and_templates(self):
        header = """
namespace cv {
class CV_EXPORTS_W ShiftPropSample
{
public:
    CV_PROP_RW int mask = 1 << 2, shifted = 8 >> 1;
    CV_PROP_RW bool less = 1 < 2, more = true;
    CV_PROP_RW Scalar color = Scalar(1, 2, 3), extra = Scalar();
    CV_PROP_RW std::vector<std::pair<int, int>> pairs, otherPairs;
};
}
"""
        with tempfile.TemporaryDirectory() as tmp:
            hdr_path = os.path.join(tmp, "shifts.hpp")
            with open(hdr_path, "wt", encoding="utf-8") as f:
                f.write(header)
            decls = hdr_parser.CppHeaderParser().parse(hdr_path)
            cls = [d for d in decls if d[0] == "class cv.ShiftPropSample"][0]
            prop_names = [p[1] for p in cls[3]]
            self.assertEqual(
                prop_names,
                ["mask", "shifted", "less", "more", "color", "extra", "pairs", "otherPairs"],
            )


if __name__ == "__main__":
    unittest.main()
