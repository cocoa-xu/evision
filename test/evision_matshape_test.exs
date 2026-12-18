defmodule Evision.MatShape.Test do
  use ExUnit.Case

  alias Evision.DNN.Net

  test "MatShape default constructor returns an empty struct" do
    ms = Evision.MatShape.matShape()
    assert %Evision.MatShape{} = ms
    assert Evision.MatShape.empty(ms) == true
  end

  test "MatShape methods accept integer lists as self and chain cleanly" do
    assert [1, 3, 1, 4] |> Evision.MatShape.squeeze() == [3, 4]
    assert [1, 3, 1, 4] |> Evision.MatShape.squeeze() |> Evision.MatShape.flatten() == [12]
    assert [1, 3, 4, 4] |> Evision.MatShape.reshape([1, 48]) == [1, 48]
    assert [3, 4] |> Evision.MatShape.unsqueeze([0]) == [1, 3, 4]
    assert [1, 3, 4, 4] |> Evision.MatShape.clear() == []
    assert Evision.MatShape.isScalar([]) == true
    assert Evision.MatShape.empty([]) == false
    assert Evision.MatShape.empty([0, 3]) == true
    assert Evision.MatShape.empty([1, 2]) == false
    assert {:error, _} = Evision.MatShape.empty("not a shape")
  end

  @tag :dnn
  test "DNN.Net.getLayerShapes, getFLOPS, getMemoryConsumption, and setInputShape accept and return lists of integers" do
    net = Net.net()
    f32 = Evision.Constant.cv_32F()
    assert 1 == Net.addLayerToPrev(net, "relu", "ReLU", f32, %{})

    {in_shapes, out_shapes} =
      Net.getLayerShapes(net,
        netInputShape: [1, 3, 4, 4],
        netInputType: f32,
        layerId: 1
      )

    assert in_shapes == [[1, 3, 4, 4]]
    assert out_shapes == [[1, 3, 4, 4]]

    {in_shapes_multi, out_shapes_multi} =
      Net.getLayerShapes(net,
        netInputShapes: [[1, 3, 4, 4]],
        netInputTypes: [f32],
        layerId: 1
      )

    assert in_shapes_multi == [[1, 3, 4, 4]]
    assert out_shapes_multi == [[1, 3, 4, 4]]

    flops = Net.getFLOPS(net, [[1, 3, 4, 4]], [f32])
    assert is_integer(flops) and flops >= 0

    {weights, blobs} = Net.getMemoryConsumption(net, [[1, 3, 4, 4]], [f32])
    assert is_integer(weights) and weights >= 0
    assert is_integer(blobs) and blobs > 0

    assert %Net{} = Net.setInputsNames(net, ["data"])
    assert %Net{} = Net.setInputShape(net, "data", [1, 3, 4, 4])
  end

  @tag :dnn
  test "MatShape conversion rejects non-integer lists and oversized shapes" do
    net = Net.net()
    f32 = Evision.Constant.cv_32F()
    assert 1 == Net.addLayerToPrev(net, "relu", "ReLU", f32, %{})

    assert_raise ArgumentError, fn ->
      Net.getLayerShapes(net, netInputShape: ["bad"], netInputType: f32, layerId: 1)
    end

    assert_raise ArgumentError, fn ->
      Net.getLayerShapes(net,
        netInputShape: [1, 2, 3, 4, 5, 6, 7, 8, 9, 10],
        netInputType: f32,
        layerId: 1
      )
    end
  end
end
