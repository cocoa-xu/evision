import os
import sys

sys.path.insert(0, os.path.join(os.path.dirname(__file__), ".."))

from emit.elixir.helpers import map_argtype_in_spec_elixir, map_argtype_to_guard_elixir
from emit.erlang.helpers import map_argtype_in_spec_erlang, map_argtype_to_guard_erlang
from ir.args import ArgInfo


IMDECODE_DECLS = [
    ["cv.imdecodeanimation"],
    ["cv.imdecodeWithMetadata"],
    ["cv.imdecodemulti"],
]


def test_arginfo_binary_buf_flag():
    buf = ArgInfo("Mat", "buf", "", ())
    assert buf.crepr() == 'ArgInfo("buf", 32)'
    assert buf.crepr(binary_buf=True) == 'ArgInfo("buf", 160)'

    out = ArgInfo("Mat", "dst", "", ("/O",))
    assert out.crepr(binary_buf=True) == 'ArgInfo("dst", 1)'


def test_elixir_imdecode_buf_guard_and_spec():
    for decl in IMDECODE_DECLS:
        guard = map_argtype_to_guard_elixir("buf", "Mat", classname="", decl=decl)
        assert "is_binary(buf)" in guard
        assert "is_struct(buf, Evision.Mat)" in guard

        spec = map_argtype_in_spec_elixir("", "Mat", True, decl)
        assert spec == "binary() | Evision.Mat.maybe_mat_in()"

    other_guard = map_argtype_to_guard_elixir("src", "Mat", classname="", decl=["cv.GaussianBlur"])
    assert "is_binary" not in other_guard
    assert map_argtype_in_spec_elixir("", "Mat", True, ["cv.GaussianBlur"]) == "Evision.Mat.maybe_mat_in()"


def test_erlang_imdecode_buf_guard_and_spec():
    for decl in IMDECODE_DECLS:
        guard = map_argtype_to_guard_erlang("Buf", "Mat", classname="", decl=decl)
        assert guard == "(is_binary(Buf) orelse (is_tuple(Buf) andalso (element(1, Buf) == evision_mat)))"

        spec = map_argtype_in_spec_erlang("", "Mat", True, decl)
        assert spec == "binary() | #evision_mat{}"

    other_guard = map_argtype_to_guard_erlang("Src", "Mat", classname="", decl=["cv.GaussianBlur"])
    assert "is_binary" not in other_guard
    assert map_argtype_in_spec_erlang("", "Mat", True, ["cv.GaussianBlur"]) == "#evision_mat{}"
