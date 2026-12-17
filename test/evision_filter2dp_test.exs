defmodule Evision.Filter2Dp.Test do
  use ExUnit.Case

  test "filter2Dp applies scale, shift, ddepth, borderType, and forwards borderValue from params map" do
    img = Evision.Mat.full({8, 8}, 90.0, :f32)
    kernel = Evision.Mat.full({3, 3}, 1.0, :f32)

    out =
      Evision.filter2Dp(img, kernel,
        params: %{
          ddepth: Evision.Constant.cv_32F(),
          scale: 1.0 / 9.0,
          shift: 5.0
        }
      )

    assert %Evision.Mat{shape: {8, 8}, type: {:f, 32}} = out
    assert_in_delta Evision.Mat.at(out, 0), 95.0, 1.0e-3

    # borderValue is parsed as cv::Scalar and forwarded to OpenCV (not dropped by hdr_parser)
    assert %Evision.Mat{shape: {8, 8}, type: {:f, 32}} =
             Evision.filter2Dp(img, kernel,
               params: %{
                 borderType: Evision.Constant.cv_BORDER_CONSTANT(),
                 borderValue: {0.0, 0.0, 0.0, 0.0}
               }
             )

    assert_raise ArgumentError, fn ->
      Evision.filter2Dp(img, kernel, params: %{borderValue: "not_a_scalar"})
    end
  end

  test "filter2Dp and map converters reject non-map params instead of silently using defaults" do
    img = Evision.Mat.zeros({8, 8}, :f32)
    kernel = Evision.Mat.full({3, 3}, 1.0, :f32)

    assert %Evision.Mat{shape: {8, 8}} = Evision.filter2Dp(img, kernel)

    assert_raise ArgumentError, fn ->
      Evision.filter2Dp(img, kernel, params: 123)
    end

    assert_raise ArgumentError, fn ->
      Evision.Utils.copyMatAndDumpNamedArguments(img, params: "not_a_map")
    end

    assert_raise ArgumentError, fn ->
      Evision.huMoments(m: 123)
    end
  end
end
