import os
import re
import sys
from types import SimpleNamespace

sys.path.insert(0, os.path.join(os.path.dirname(__file__), ".."))

import module_generator as MG
from config.struct_types import STRUCT_TYPES
from helper import get_module_func_name, map_argtype_to_type
from ir.classes import ClassInfo
from ir.functions import FuncInfo, _cpp_arg_specificity
from ir.props import ClassProp
from ir.inheritance import flatten_methods
from pipeline import Pipeline


def _clause_heads(gen, kind, name, arity):
    clauses = sorted(gen.function[kind][name][arity], key=lambda x: -x[0])
    if kind == "elixir":
        return [re.search(r"^\s*def (.*)$", code, re.M).group(1) for _, code in clauses]
    return [code.splitlines()[0] for _, code in clauses]


class TestInheritanceFlattening:
    def test_tracker_vit_inherits_tracker_methods(self):
        tracker = ClassInfo("cv.Tracker")
        tracker.methods["init"] = FuncInfo("Tracker", "init", "init", False, "cv", False)
        tracker.methods["init"].add_variant(
            ["cv.Tracker.init", "void", [], [["Mat", "image", "", []], ["Rect", "boundingBox", "", []]], None, ""]
        )
        tracker.methods["update"] = FuncInfo("Tracker", "update", "update", False, "cv", False)
        tracker.methods["update"].add_variant(
            ["cv.Tracker.update", "bool", [], [["Mat", "image", "", []], ["Rect", "boundingBox", "", []]], None, ""]
        )
        tracker.methods["getTrackingScore"] = FuncInfo("Tracker", "getTrackingScore", "getTrackingScore", False, "cv", False)
        tracker.methods["getTrackingScore"].add_variant(
            ["cv.Tracker.getTrackingScore", "float", [], [], None, ""]
        )

        vit = ClassInfo("cv.TrackerVit")
        vit.base = "Tracker"
        vit.methods["create"] = FuncInfo("TrackerVit", "create", "cv::TrackerVit::create", False, "cv", True)

        methods = flatten_methods(vit, SimpleNamespace(classes={"Tracker": tracker, "TrackerVit": vit}))
        assert {"create", "init", "update", "getTrackingScore"} <= set(methods.keys())

    def test_charuco_board_inherits_board_methods_and_generates_simple_ptr_call(self):
        board = ClassInfo("cv.aruco.Board")
        board.issimple = True
        board.methods["generateImage"] = FuncInfo("aruco_Board", "generateImage", "generateImage", False, "cv.aruco", False)
        board.methods["generateImage"].add_variant(
            ["cv.aruco.Board.generateImage", "void", [], [["Size", "outSize", "", []], ["Mat", "img", "", ["/O"]]], None, ""]
        )

        charuco = ClassInfo("cv.aruco.CharucoBoard")
        charuco.issimple = True
        charuco.base = "aruco_Board"

        codegen = SimpleNamespace(
            classes={"aruco_Board": board, "aruco_CharucoBoard": charuco},
            enums={},
            py_signatures={},
        )
        methods = flatten_methods(charuco, codegen)
        assert "generateImage" in methods
        cpp = methods["generateImage"].gen_code(codegen)
        assert "static_cast<cv::aruco::Board*>(_self_)->generateImage(" in cpp
        assert "_self_.get()" not in cpp

    def test_inherited_ptr_method_uses_base_static_cast_for_hidden_overloads(self):
        base = ClassInfo("cv.detail.ExposureCompensator")
        base.methods["feed"] = FuncInfo("detail_ExposureCompensator", "feed", "feed", False, "cv.detail", False)
        base.methods["feed"].add_variant(["cv.detail.ExposureCompensator.feed", "void", [], [], None, ""])

        derived = ClassInfo("cv.detail.BlocksChannelsCompensator")
        derived.base = "detail_ExposureCompensator"

        codegen = SimpleNamespace(
            classes={"detail_ExposureCompensator": base, "detail_BlocksChannelsCompensator": derived},
            enums={},
            py_signatures={},
        )
        methods = flatten_methods(derived, codegen)
        cpp = methods["feed"].gen_code(codegen)
        assert "static_cast<cv::detail::ExposureCompensator*>(_self_.get())->feed(" in cpp

    def test_dense_optical_flow_inherits_calc_and_algorithm_methods(self):
        algo = ClassInfo("cv.Algorithm")
        algo.methods["empty"] = FuncInfo("Algorithm", "empty", "empty", False, "cv", False)
        algo.methods["empty"].add_variant(["cv.Algorithm.empty", "bool", [], [], None, ""])

        dense = ClassInfo("cv.DenseOpticalFlow")
        dense.base = "Algorithm"
        dense.methods["calc"] = FuncInfo("DenseOpticalFlow", "calc", "calc", False, "cv", False)
        dense.methods["calc"].add_variant(["cv.DenseOpticalFlow.calc", "void", [], [], None, ""])

        dis = ClassInfo("cv.DISOpticalFlow")
        dis.base = "DenseOpticalFlow"

        classes = {"Algorithm": algo, "DenseOpticalFlow": dense, "DISOpticalFlow": dis}
        methods = flatten_methods(dis, SimpleNamespace(classes=classes))
        assert {"calc", "empty"} <= set(methods.keys())

    def test_static_base_methods_are_not_flattened_into_subclasses(self):
        base = ClassInfo("cv.detail.ExposureCompensator")
        base.methods["createDefault"] = FuncInfo(
            "detail_ExposureCompensator", "createDefault", "cv::detail::ExposureCompensator::createDefault", False, "cv.detail", True
        )
        base.methods["feed"] = FuncInfo(
            "detail_ExposureCompensator", "feed", "feed", False, "cv.detail", False
        )
        derived = ClassInfo("cv.detail.GainCompensator")
        derived.base = "detail_ExposureCompensator"

        classes = {"detail_ExposureCompensator": base, "detail_GainCompensator": derived}
        methods = flatten_methods(derived, SimpleNamespace(classes=classes))
        assert "feed" in methods
        assert "createDefault" not in methods

    def test_newly_flattened_subclasses_have_struct_types_and_module_writers(self):
        for key in (
            "ALIKED_Params",
            "ALIKED.Params",
            "QRCodeDetectorAruco_Params",
            "QRCodeDetectorAruco.Params",
            "ChiHistogramCostExtractor",
            "EMDL1HistogramCostExtractor",
            "Saliency.MotionSaliency",
            "Saliency.Objectness",
            "XImgProc.SelectiveSearchSegmentationStrategyColor",
            "XImgProc.SelectiveSearchSegmentationStrategyFill",
            "XImgProc.SelectiveSearchSegmentationStrategySize",
            "XImgProc.SelectiveSearchSegmentationStrategyTexture",
        ):
            assert key in STRUCT_TYPES

        pipe = Pipeline(["ximgproc"], ["elixir", "erlang"])
        pipe.clear()
        for suffix in ("Color", "Fill", "Size", "Texture"):
            mod_name = f"ximgproc_segmentation_SelectiveSearchSegmentationStrategy{suffix}"
            writer, _ = pipe.get_module_writer(
                mod_name,
                f"cv::ximgproc::segmentation::SelectiveSearchSegmentationStrategy{suffix}",
                f"SelectiveSearchSegmentationStrategy{suffix}",
                is_ns=False,
            )
            assert writer.module_name == f"XImgProc.SelectiveSearchSegmentationStrategy{suffix}"


class TestDefaultConstructorSynthesis:
    def test_synthesizes_default_ctor_for_concrete_simple_structs_only(self):
        pipe = Pipeline(["core", "ptcloud", "dnn"], ["elixir", "erlang"])
        pipe.clear()
        pipe.parser = SimpleNamespace(namespaces={"cv", "cv.dnn"})

        # Concrete struct CV_EXPORTS_W_SIMPLE with methods (like TriangleRasterizeSettings)
        pipe.add_class("struct", "cv.TriangleRasterizeSettings", ["struct cv.TriangleRasterizeSettings", "", ["/Simple"], []])
        pipe.add_func(["cv.TriangleRasterizeSettings.setShadingType", "TriangleRasterizeSettings", [], [["int", "st", "", []]], None, ""])

        # Concrete struct CV_EXPORTS_W_SIMPLE with properties (like MSTEdge)
        pipe.add_class("struct", "cv.MSTEdge", ["struct cv.MSTEdge", "", ["/Simple"], [["int", "source", "", ["/RW"]]]])

        # Class CV_EXPORTS_W_SIMPLE (like dnn::TextDetectionModel with protected ctor)
        pipe.add_class("class", "cv.dnn.TextDetectionModel", ["class cv.dnn.TextDetectionModel", "", ["/Simple"], []])
        pipe.add_func(["cv.dnn.TextDetectionModel.detect", "void", [], [], None, ""])

        # Base struct (has subclass)
        pipe.add_class("struct", "cv.ProjectorBase", ["struct cv.ProjectorBase", "", ["/Simple"], [["float", "scale", "", ["/RW"]]]])
        pipe.add_class("struct", "cv.SphericalProjector", ["struct cv.SphericalProjector", ": ProjectorBase", ["/Simple"], []])
        pipe.classes["SphericalProjector"].base = "ProjectorBase"
        pipe.add_func(["cv.SphericalProjector.mapForward", "void", [], [], None, ""])

        # Empty marker struct (0 props, 0 methods)
        pipe.add_class("struct", "cv.EmptyFlags", ["struct cv.EmptyFlags", "", ["/Simple"], []])

        pipe._synthesize_default_constructors()

        assert pipe.classes["TriangleRasterizeSettings"].constructor is not None
        assert pipe.classes["MSTEdge"].constructor is not None
        assert pipe.classes["SphericalProjector"].constructor is not None
        assert pipe.classes["dnn_TextDetectionModel"].constructor is None
        assert pipe.classes["ProjectorBase"].constructor is None
        assert pipe.classes["EmptyFlags"].constructor is None

    def test_mst_edge_module_func_name_uses_camel_case(self):
        rejected, name = get_module_func_name("MSTEdge", False, "cv::MSTEdge")
        assert not rejected
        assert name == "mstEdge"


class TestNestedConstructorNaming:
    def test_nested_uppercase_and_namespaced_params_constructors_emit_params(self, monkeypatch):
        monkeypatch.setattr(MG, "unique_signatures", {})
        monkeypatch.setattr(MG, "nif_declared", {})

        for cname, cls_id, mod_name, ns_list, ctor_name in (
            ("cv::ALIKED::Params", "ALIKED_Params", "ALIKED.Params", ["ALIKED", "Params"], "ALIKED_Params"),
            ("cv::QRCodeDetectorAruco::Params", "QRCodeDetectorAruco_Params", "QRCodeDetectorAruco.Params", ["QRCodeDetectorAruco", "Params"], "QRCodeDetectorAruco_Params"),
            ("cv::QRCodeEncoder::Params", "QRCodeEncoder_Params", "QRCodeEncoder.Params", ["QRCodeEncoder", "Params"], "QRCodeEncoder_Params"),
            ("cv::ximgproc::EdgeDrawing::Params", "ximgproc_EdgeDrawing_Params", "XImgProc.EdgeDrawing.Params", ["ximgproc", "EdgeDrawing", "Params"], "ximgproc_EdgeDrawing_Params"),
            ("cv::structured_light::SinusoidalPattern::Params", "structured_light_SinusoidalPattern_Params", "StructuredLight.SinusoidalPattern.Params", ["structured_light", "SinusoidalPattern", "Params"], "structured_light_SinusoidalPattern_Params"),
        ):
            func = FuncInfo(cls_id, ctor_name, f"{cname}::Params", True, "cv", False)
            func.add_variant([f"cv.{cls_id}.Params", "", [], [], None, ""])
            gen = MG.ModuleGenerator(mod_name)
            gen.gen_constructor(cname, cls_id, func, ns_list)
            assert "params" in gen.function["elixir"]
            assert 0 in gen.function["elixir"]["params"]
            assert "params" in gen.function["erlang"]
            assert 0 in gen.function["erlang"]["params"]

    def test_existing_namespaced_constructor_names_are_preserved(self, monkeypatch):
        monkeypatch.setattr(MG, "unique_signatures", {})
        monkeypatch.setattr(MG, "nif_declared", {})

        for cname, cls_id, mod_name, ns_list, ctor_name, expected in (
            ("cv::dnn::TextDetectionModel_DB", "dnn_TextDetectionModel_DB", "DNN.TextDetectionModelDB", ["dnn", "TextDetectionModel_DB"], "dnn_TextDetectionModel_DB", "textDetectionModelDB"),
            ("cv::dnn::TextDetectionModel_EAST", "dnn_TextDetectionModel_EAST", "DNN.TextDetectionModelEAST", ["dnn", "TextDetectionModel_EAST"], "dnn_TextDetectionModel_EAST", "textDetectionModelEAST"),
            ("cv::line_descriptor::LSDDetector", "line_descriptor_LSDDetector", "LineDescriptor.LSDDetector", ["line_descriptor", "LSDDetector"], "line_descriptor_LSDDetector", "lSDDetector"),
            ("cv::ppf_match_3d::ICP", "ppf_match_3d_ICP", "PPFMatch3D.ICP", ["ppf_match_3d", "ICP"], "ppf_match_3d_ICP", "iCP"),
            ("cv::xfeatures2d::BOWKMeansTrainer", "xfeatures2d_BOWKMeansTrainer", "XFeatures2D.BOWKMeansTrainer", ["xfeatures2d", "BOWKMeansTrainer"], "xfeatures2d_BOWKMeansTrainer", "bOWKMeansTrainer"),
        ):
            func = FuncInfo(cls_id, ctor_name, f"{cname}::{ns_list[-1]}", True, "cv", False)
            func.add_variant([f"cv.{cls_id}.{ns_list[-1]}", "", [], [], None, ""])
            gen = MG.ModuleGenerator(mod_name)
            gen.gen_constructor(cname, cls_id, func, ns_list)
            assert expected in gen.function["elixir"]
            assert expected in gen.function["erlang"]
            assert gen.legacy_names == {"elixir": {}, "erlang": {}}

    def test_renamed_constructors_keep_their_old_names_as_deprecated_aliases(self, monkeypatch):
        monkeypatch.setattr(MG, "unique_signatures", {})
        monkeypatch.setattr(MG, "nif_declared", {})

        for cname, cls_id, mod_name, ns_list, legacy in (
            ("cv::ALIKED::Params", "ALIKED_Params", "ALIKED.Params", ["ALIKED", "Params"], "aliked_params"),
            ("cv::QRCodeDetectorAruco::Params", "QRCodeDetectorAruco_Params", "QRCodeDetectorAruco.Params", ["QRCodeDetectorAruco", "Params"], "qrcodedetectoraruco_params"),
            ("cv::ximgproc::EdgeDrawing::Params", "ximgproc_EdgeDrawing_Params", "XImgProc.EdgeDrawing.Params", ["ximgproc", "EdgeDrawing", "Params"], "ximgproc_EdgeDrawing_Params"),
            ("cv::structured_light::SinusoidalPattern::Params", "structured_light_SinusoidalPattern_Params", "StructuredLight.SinusoidalPattern.Params", ["structured_light", "SinusoidalPattern", "Params"], "structured_light_SinusoidalPattern_Params"),
        ):
            func = FuncInfo(cls_id, cls_id, f"{cname}::Params", True, "cv", False)
            func.add_variant([f"cv.{cls_id}.Params", "", [], [], None, ""])
            gen = MG.ModuleGenerator(mod_name)
            gen.gen_constructor(cname, cls_id, func, ns_list)
            gen.gen_property(cname, cls_id, "maxCategories", ClassProp(["int", "maxCategories", "", ["/RW"]]))

            for kind in ("elixir", "erlang"):
                assert gen.legacy_names[kind] == {(legacy, 0): "params", (legacy, 1): "params"}
                gen.end(kind)

            elixir = gen.get_generated_code("elixir")
            assert f'@deprecated "Use params/0 instead"\n  def {legacy}(), do: params()\n' in elixir
            assert f"def {legacy}(arg1), do: params(arg1)\n" in elixir

            erlang = gen.get_generated_code("erlang")
            assert f"{legacy}() ->\n  params().\n" in erlang
            assert f"{legacy}(Arg1) ->\n  params(Arg1).\n" in erlang
            assert f'{{{legacy}, 0, "use params/0 instead"}}' in gen.get_erlang_attributes()

    def test_constructor_published_as_params_gets_no_alias(self, monkeypatch):
        monkeypatch.setattr(MG, "unique_signatures", {})
        monkeypatch.setattr(MG, "nif_declared", {})

        func = FuncInfo("QRCodeEncoder_Params", "QRCodeEncoder_Params", "cv::QRCodeEncoder::Params::Params", True, "cv", False)
        func.add_variant(["cv.QRCodeEncoder_Params.Params", "", [], [], None, ""])
        gen = MG.ModuleGenerator("QRCodeEncoder.Params")
        gen.gen_constructor("cv::QRCodeEncoder::Params", "QRCodeEncoder_Params", func, ["QRCodeEncoder", "Params"])

        assert "params" in gen.function["elixir"]
        assert gen.legacy_names == {"elixir": {}, "erlang": {}}
        assert gen.get_erlang_attributes() == ""

    def test_legacy_alias_is_skipped_when_the_old_name_is_a_real_function(self):
        gen = MG.ModuleGenerator("ALIKED.Params")
        gen.add_function("elixir", "aliked_params", 0, guards_count=0, generated_code="  def aliked_params(), do: :real\n")
        gen.add_function("elixir", "params", 0, guards_count=0, generated_code="  def params(), do: :new\n")
        gen.legacy_names["elixir"][("aliked_params", 0)] = "params"
        gen.end("elixir")

        elixir = gen.get_generated_code("elixir")
        assert "@deprecated" not in elixir
        assert elixir.count("def aliked_params()") == 1


class TestOverloadGuardSpecificity:
    def test_bool_signature_code_is_distinct_from_string(self):
        assert map_argtype_to_type("bool") != map_argtype_to_type("String")

    def test_apply_colormap_orders_integer_before_input_array_in_elixir_and_erlang(self, monkeypatch):
        monkeypatch.setattr(MG, "unique_signatures", {})
        monkeypatch.setattr(MG, "nif_declared", {})
        func = FuncInfo("", "applyColorMap", "cv::applyColorMap", False, "cv", False)
        func.add_variant(
            ["cv.applyColorMap", "void", [], [["Mat", "src", "", []], ["Mat", "dst", "", ["/O"]], ["int", "colormap", "", []]], None, ""]
        )
        func.add_variant(
            ["cv.applyColorMap", "void", [], [["Mat", "src", "", []], ["Mat", "dst", "", ["/O"]], ["Mat", "userColor", "", []]], None, ""]
        )
        gen = MG.ModuleGenerator("Evision")
        gen.gen_ns_method("cv", "applyColorMap", func, namespace_list=None)

        ex_heads = _clause_heads(gen, "elixir", "applyColorMap", 2)
        assert len(ex_heads) == 2
        assert "is_integer(colormap)" in ex_heads[0]
        assert "userColor" in ex_heads[1]

        erl_heads = _clause_heads(gen, "erlang", "applyColorMap", 2)
        assert len(erl_heads) == 2
        assert any("is_integer(Colormap)" in h for h in erl_heads)
        assert any("evision_mat" in h for h in erl_heads)

    def test_dict_value_keeps_integer_before_number_in_elixir_and_erlang(self, monkeypatch):
        monkeypatch.setattr(MG, "unique_signatures", {})
        monkeypatch.setattr(MG, "nif_declared", {})
        func = FuncInfo("dnn_DictValue", "DictValue", "cv::dnn::DictValue::DictValue", True, "cv.dnn", False)
        func.add_variant(["cv.dnn.DictValue.DictValue", "", [], [["int", "i", "", []]], None, ""])
        func.add_variant(["cv.dnn.DictValue.DictValue", "", [], [["double", "p", "", []]], None, ""])
        func.add_variant(["cv.dnn.DictValue.DictValue", "", [], [["String", "s", "", []]], None, ""])
        gen = MG.ModuleGenerator("DNN.DictValue")
        gen.gen_constructor("cv::dnn::DictValue", "dnn_DictValue", func, ["dnn", "DictValue"])

        ex_heads = [h for h in _clause_heads(gen, "elixir", "dictValue", 1) if "named_args" not in h]
        assert any("is_integer(i)" in h for h in ex_heads)
        assert any("is_number(p)" in h for h in ex_heads)
        int_idx = next(i for i, h in enumerate(ex_heads) if "is_integer(i)" in h)
        num_idx = next(i for i, h in enumerate(ex_heads) if "is_number(p)" in h)
        assert int_idx < num_idx

        erl_heads = [h for h in _clause_heads(gen, "erlang", "dictValue", 1) if "NamedArgs" not in h]
        erl_int_idx = next(i for i, h in enumerate(erl_heads) if "is_integer(" in h)
        erl_num_idx = next(i for i, h in enumerate(erl_heads) if "is_number(" in h)
        assert erl_int_idx < erl_num_idx

    def test_filestorage_write_orders_scalars_and_bool_before_mat_in_beam_and_cpp(self, monkeypatch):
        monkeypatch.setattr(MG, "unique_signatures", {})
        monkeypatch.setattr(MG, "nif_declared", {})
        fs = ClassInfo("cv.FileStorage")
        fs.issimple = True
        func = FuncInfo("FileStorage", "write", "write", False, "cv", False)
        for tp in ("int", "bool", "int64_t", "double", "String", "Mat", "vector_String"):
            func.add_variant(
                ["cv.FileStorage.write", "void", [], [["String", "name", "", []], [tp, "val", "", []]], None, ""]
            )
        gen = MG.ModuleGenerator("FileStorage")
        gen.gen_method("cv::FileStorage", "write", func, ["FileStorage"])

        ex_heads = _clause_heads(gen, "elixir", "write", 3)
        int_idx = next(i for i, h in enumerate(ex_heads) if "is_integer(val)" in h)
        bool_idx = next(i for i, h in enumerate(ex_heads) if "is_boolean(val)" in h)
        num_idx = next(i for i, h in enumerate(ex_heads) if "is_number(val)" in h and "Evision.Mat" not in h)
        mat_idx = next(i for i, h in enumerate(ex_heads) if "Evision.Mat" in h)
        assert int_idx < num_idx < mat_idx
        assert bool_idx < mat_idx

        erl_heads = _clause_heads(gen, "erlang", "write", 3)
        erl_int_idx = next(i for i, h in enumerate(erl_heads) if "is_integer(Val)" in h)
        erl_bool_idx = next(i for i, h in enumerate(erl_heads) if "is_boolean(Val)" in h)
        erl_num_idx = next(i for i, h in enumerate(erl_heads) if "is_number(Val)" in h and "is_map" not in h)
        assert erl_int_idx < erl_num_idx
        assert erl_bool_idx >= 0

        cpp = func.gen_code(SimpleNamespace(classes={"FileStorage": fs}, enums={}, py_signatures={}))
        val_types = [
            line.strip().split()[0]
            for line in cpp.splitlines()
            if line.strip().endswith(" val;") or " val=" in line
        ]
        assert val_types.index("int") < val_types.index("int64_t") < val_types.index("double") < val_types.index("bool") < val_types.index("String") < val_types.index("Mat")

    def test_cpp_overload_tries_bool_before_string_types(self):
        for tp in ("String", "cv::String", "string", "std::string", "c_string"):
            assert _cpp_arg_specificity("bool") > _cpp_arg_specificity(tp)

    def test_cpp_overload_tries_int_and_string_before_layer_id_and_dict_value(self):
        for tp in ("LayerId", "DictValue", "dnn::DictValue", "cv::dnn::DictValue"):
            assert _cpp_arg_specificity("int") > _cpp_arg_specificity("String") > _cpp_arg_specificity(tp)

        net = ClassInfo("cv.dnn.Net")
        net.issimple = True
        variants = (
            ["cv.dnn.Net.getLayer", "Ptr_Layer", [], [["int", "layerId", "", []]], None, ""],
            ["cv.dnn.Net.getLayer", "Ptr_Layer", [], [["String", "layerName", "", []]], None, ""],
            ["cv.dnn.Net.getLayer", "Ptr_Layer", [], [["LayerId", "layerId", "", []]], None, ""],
        )
        for ordered in (variants, tuple(reversed(variants))):
            func = FuncInfo("dnn_Net", "getLayer", "getLayer", False, "cv.dnn", False)
            for decl in ordered:
                func.add_variant(decl)
            cpp = func.gen_code(SimpleNamespace(classes={"dnn_Net": net}, enums={}, py_signatures={}))
            arg_types = [
                line.strip().split()[0]
                for line in cpp.splitlines()
                if line.strip().endswith(" layerId;") or line.strip().endswith(" layerName;")
            ]
            assert arg_types == ["int", "String", "LayerId"]

    def test_cpp_overload_orders_mat_before_umat(self):
        for order in (("UMat", "Mat"), ("Mat", "UMat")):
            func = FuncInfo("", "createLaplacePyr", "cv::detail::createLaplacePyr", False, "cv.detail", False)
            for tp in order:
                func.add_variant(
                    ["cv.detail.createLaplacePyr", "void", [], [[tp, "img", "", []], ["int", "num_levels", "", []], ["vector_UMat", "pyr", "", ["/IO"]]], None, ""]
                )
            cpp = func.gen_code(SimpleNamespace(classes={}, enums={}, py_signatures={}))
            img_types = [
                line.strip().split()[0]
                for line in cpp.splitlines()
                if line.strip().endswith(" img;")
            ]
            assert img_types == ["Mat", "UMat"]


class TestSnakeCaseNamespaceFunctions:
    def test_pipeline_tags_static_method_mirrors_only(self):
        pipe = Pipeline(["core", "features"], ["elixir", "erlang"])
        pipe.clear()
        pipe.parser = SimpleNamespace(namespaces={"cv"})

        pipe.add_class("class", "cv.ORB", ["class cv.ORB", "", [], []])
        pipe.add_func(["cv.ORB.create", "Ptr_ORB", ["/S"], [], None, ""])
        pipe.add_func([
            "cv.bitwise_and", "void", [],
            [["Mat", "src1", "", []], ["Mat", "src2", "", []], ["Mat", "dst", "", ["/O"]], ["Mat", "mask", "noArray()", []]],
            None, "",
        ])

        ns_funcs = pipe.namespaces["cv"].funcs
        assert ns_funcs["ORB_create"].is_static_mirror is True
        assert ns_funcs["bitwise_and"].is_static_mirror is False

    def test_real_snake_case_ns_function_emitted_while_static_mirror_skipped(self, monkeypatch):
        monkeypatch.setattr(MG, "unique_signatures", {})
        monkeypatch.setattr(MG, "nif_declared", {})

        bw = FuncInfo("", "bitwise_and", "cv::bitwise_and", False, "cv", False)
        bw.add_variant([
            "cv.bitwise_and", "void", [],
            [["Mat", "src1", "", []], ["Mat", "src2", "", []], ["Mat", "dst", "", ["/O"]], ["Mat", "mask", "noArray()", []]],
            None, "",
        ])

        mirror = FuncInfo("", "ORB_create", "cv::ORB::create", False, "cv", False)
        mirror.is_static_mirror = True
        mirror.add_variant(["cv.ORB.create", "Ptr_ORB", ["/S"], [], None, ""])

        gen = MG.ModuleGenerator("Evision")
        gen.gen_ns_method("cv", "bitwise_and", bw, namespace_list=None)
        gen.gen_ns_method("cv", "ORB_create", mirror, namespace_list=None)

        assert "bitwise_and" in gen.function["elixir"]
        assert 2 in gen.function["elixir"]["bitwise_and"]
        assert 3 in gen.function["elixir"]["bitwise_and"]
        assert "bitwise_and" in gen.function["erlang"]
        assert "orb_create" not in gen.function["elixir"]
        assert "ORB_create" not in gen.function["elixir"]

    def test_snake_case_ns_function_outside_the_allowed_prefixes_is_skipped(self, monkeypatch):
        monkeypatch.setattr(MG, "unique_signatures", {})
        monkeypatch.setattr(MG, "nif_declared", {})

        func = FuncInfo("", "denoise_TVL1", "cv::denoise_TVL1", False, "cv", False)
        func.add_variant([
            "cv.denoise_TVL1", "void", [],
            [["vector_Mat", "observations", "", []], ["Mat", "result", "", ["/IO"]]],
            None, "",
        ])
        gen = MG.ModuleGenerator("Evision")
        gen.gen_ns_method("cv", "denoise_TVL1", func, namespace_list=None)

        assert "denoise_TVL1" not in gen.function.get("elixir", {})
        assert "denoise_TVL1" not in gen.function.get("erlang", {})
