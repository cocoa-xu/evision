import os
import sys

sys.path.insert(0, os.path.join(os.path.dirname(__file__), ".."))

from pipeline import Pipeline


def test_enabled_modules_keeps_deprecated_opencv4_aliases():
    p = Pipeline(["core", "calib", "features", "objdetect"], ["elixir", "erlang"])
    p.gen_enabled_modules()
    code = "".join(p.module_code["core"])

    for old_name, new_name in [
        ("calib3d", "calib"),
        ("features2d", "features"),
        ("aruco", "objdetect"),
        ("barcode", "objdetect"),
        ("mcc", "objdetect"),
    ]:
        assert f'evision::nif::atom(env, "{new_name}")' in code
        assert f'evision::nif::atom(env, "{old_name}")' in code
        assert (
            f"#if defined(HAVE_OPENCV_{old_name.upper()}) || defined(HAVE_OPENCV_{new_name.upper()})"
            in code
        )
        assert "Deprecated alias" in code
