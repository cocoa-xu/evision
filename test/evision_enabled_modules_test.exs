defmodule Evision.EnabledModulesTest do
  use ExUnit.Case, async: true

  test "exposes OpenCV 5 module keys and deprecated OpenCV 4 aliases" do
    modules = Evision.enabled_modules()
    assert is_map(modules)
    assert modules.core == true

    assert modules.calib3d == modules.calib
    assert modules.features2d == modules.features
    assert modules.aruco == modules.objdetect
    assert modules.barcode == modules.objdetect
    assert modules.mcc == modules.objdetect
  end
end
