defmodule Evision.BindingFixes.Test do
  use ExUnit.Case, async: true

  describe "inheritance flattening" do
    test "ArUco.CharucoBoard inherits Board methods including generateImage" do
      dict = Evision.ArUco.getPredefinedDictionary(Evision.Constant.cv_DICT_4X4_50())
      board = Evision.ArUco.CharucoBoard.charucoBoard({5, 7}, 0.04, 0.02, dict)
      assert is_struct(board, Evision.ArUco.CharucoBoard)

      img =
        Evision.ArUco.CharucoBoard.generateImage(board, {400, 560}, marginSize: 10, borderBits: 1)

      assert is_struct(img, Evision.Mat)
      assert img.shape == {560, 400}

      board_dict = Evision.ArUco.CharucoBoard.getDictionary(board)
      assert is_struct(board_dict, Evision.ArUco.Dictionary)

      ids = Evision.ArUco.CharucoBoard.getIds(board)
      assert is_list(ids)
      assert length(ids) == 17

      {rx, ry, rz} = Evision.ArUco.CharucoBoard.getRightBottomCorner(board)
      assert_in_delta rx, 0.2, 1.0e-4
      assert_in_delta ry, 0.28, 1.0e-4
      assert_in_delta rz, 0.0, 1.0e-4
    end

    @tag :video
    test "TrackerMIL inherits Tracker init and update" do
      tracker = Evision.TrackerMIL.create()
      assert is_struct(tracker, Evision.TrackerMIL)

      frame1 =
        Evision.Mat.zeros({64, 64}, :u8)
        |> Evision.cvtColor(Evision.Constant.cv_COLOR_GRAY2BGR())
        |> Evision.rectangle({16, 16}, {40, 40}, {255, 255, 255}, thickness: -1)

      assert %Evision.TrackerMIL{} = Evision.TrackerMIL.init(tracker, frame1, {16, 16, 24, 24})

      frame2 =
        Evision.Mat.zeros({64, 64}, :u8)
        |> Evision.cvtColor(Evision.Constant.cv_COLOR_GRAY2BGR())
        |> Evision.rectangle({18, 16}, {42, 40}, {255, 255, 255}, thickness: -1)

      {x, y, w, h} = Evision.TrackerMIL.update(tracker, frame2)
      assert is_integer(x) and is_integer(y) and w > 0 and h > 0
    end

    @tag :video
    test "TrackerVit exports inherited Tracker methods" do
      assert Code.ensure_loaded?(Evision.TrackerVit)
      assert function_exported?(Evision.TrackerVit, :init, 3)
      assert function_exported?(Evision.TrackerVit, :update, 2)
      assert function_exported?(Evision.TrackerVit, :getTrackingScore, 1)
    end

    @tag :video
    test "DISOpticalFlow inherits DenseOpticalFlow.calc" do
      flow_alg = Evision.DISOpticalFlow.create()
      assert is_struct(flow_alg, Evision.DISOpticalFlow)

      prev = Evision.Mat.zeros({64, 64}, :u8)
      prev = Evision.circle(prev, {30, 32}, 8, {255}, thickness: -1)
      next = Evision.Mat.zeros({64, 64}, :u8)
      next = Evision.circle(next, {34, 32}, 8, {255}, thickness: -1)
      flow_init = Evision.Mat.zeros({64, 64, 2}, :f32)

      flow = Evision.DISOpticalFlow.calc(flow_alg, prev, next, flow_init)
      assert is_struct(flow, Evision.Mat)
      assert flow.shape == {64, 64, 2}
    end

    @tag :photo
    test "TonemapReinhard inherits Tonemap.process and getGamma" do
      tonemap = Evision.createTonemapReinhard(gamma: 2.2)
      assert is_struct(tonemap, Evision.TonemapReinhard)
      assert_in_delta Evision.TonemapReinhard.getGamma(tonemap), 2.2, 1.0e-4

      hdr = Evision.Mat.full({32, 32}, 0.5, :f32)
      hdr3 = Evision.cvtColor(hdr, Evision.Constant.cv_COLOR_GRAY2BGR())
      ldr = Evision.TonemapReinhard.process(tonemap, hdr3)
      assert is_struct(ldr, Evision.Mat)
      assert ldr.shape == {32, 32, 3}
    end

    @tag :stitching
    test "static factory methods on base classes are not flattened into derived classes" do
      assert Code.ensure_loaded?(Evision.Detail.GainCompensator)
      assert function_exported?(Evision.Detail.GainCompensator, :feed, 4)
      refute function_exported?(Evision.Detail.GainCompensator, :createDefault, 0)
      refute function_exported?(Evision.Detail.GainCompensator, :createDefault, 1)

      assert Code.ensure_loaded?(Evision.Detail.AffineBestOf2NearestMatcher)
      refute function_exported?(Evision.Detail.AffineBestOf2NearestMatcher, :create, 0)
    end
  end

  describe "default constructors for simple structs and nested Params" do
    # TriangleRasterizeSettings lives in ptcloud, which OpenCV builds only with video.
    @tag :video
    test "TriangleRasterizeSettings default constructor and setters work" do
      settings =
        Evision.TriangleRasterizeSettings.triangleRasterizeSettings()
        |> Evision.TriangleRasterizeSettings.setShadingType(
          Evision.Constant.cv_RASTERIZE_SHADING_SHADED()
        )
        |> Evision.TriangleRasterizeSettings.setCullingMode(
          Evision.Constant.cv_RASTERIZE_CULLING_NONE()
        )

      assert is_struct(settings, Evision.TriangleRasterizeSettings)
    end

    test "MSTEdge default constructor and property setters work" do
      edge =
        Evision.MSTEdge.mstEdge()
        |> Evision.MSTEdge.set_source(0)
        |> Evision.MSTEdge.set_target(1)
        |> Evision.MSTEdge.set_weight(2.5)

      assert Evision.MSTEdge.get_source(edge) == 0
      assert Evision.MSTEdge.get_target(edge) == 1
      assert_in_delta Evision.MSTEdge.get_weight(edge), 2.5, 1.0e-6
    end

    @tag :stitching
    test "Detail.CameraParams and MatShape default constructors work" do
      cam =
        Evision.Detail.CameraParams.cameraParams()
        |> Evision.Detail.CameraParams.set_focal(500.0)

      assert_in_delta Evision.Detail.CameraParams.get_focal(cam), 500.0, 1.0e-6

      shape = Evision.MatShape.matShape()
      assert is_struct(shape, Evision.MatShape)
      assert Evision.MatShape.empty(shape) == true
    end

    test "ALIKED.Params and QRCodeDetectorAruco.Params expose params/0" do
      aliked_params =
        Evision.ALIKED.Params.params()
        |> Evision.ALIKED.Params.set_inputSize({320, 320})

      assert Evision.ALIKED.Params.get_inputSize(aliked_params) == {320, 320}

      qr_params = Evision.QRCodeDetectorAruco.Params.params()
      assert is_struct(qr_params, Evision.QRCodeDetectorAruco.Params)
    end

    test "renamed Params constructors keep their old names as deprecated aliases" do
      for {module, legacy_name} <- [
            {Evision.ALIKED.Params, :aliked_params},
            {Evision.QRCodeDetectorAruco.Params, :qrcodedetectoraruco_params}
          ] do
        assert {{legacy_name, 0}, "Use params/0 instead"} in module.__info__(:deprecated)
        assert is_struct(apply(module, legacy_name, []), module)
      end
    end

    @tag :dnn
    test "DNN text detection model constructors keep their names" do
      assert Code.ensure_loaded?(Evision.DNN.TextDetectionModelDB)
      assert function_exported?(Evision.DNN.TextDetectionModelDB, :textDetectionModelDB, 1)
      assert Code.ensure_loaded?(Evision.DNN.TextDetectionModelEAST)
      assert function_exported?(Evision.DNN.TextDetectionModelEAST, :textDetectionModelEAST, 1)
    end
  end

  describe "UMat NIF conversion" do
    @tag :stitching
    test "Detail.ImageFeatures.set_descriptors accepts both UMat getter output and Evision.Mat" do
      feat = Evision.Detail.ImageFeatures.imageFeatures()
      assert is_struct(feat, Evision.Detail.ImageFeatures)

      # Round-trip the UMat returned by get_descriptors/1
      empty_umat = Evision.Detail.ImageFeatures.get_descriptors(feat)

      assert %Evision.Detail.ImageFeatures{} =
               Evision.Detail.ImageFeatures.set_descriptors(feat, empty_umat)

      # Set from an Evision.Mat and read back via UMat.get/1
      src = Evision.Mat.literal([[1.0, 2.0, 3.0], [4.0, 5.0, 6.0]], :f32)
      feat = Evision.Detail.ImageFeatures.set_descriptors(feat, src)
      umat_out = Evision.Detail.ImageFeatures.get_descriptors(feat)
      assert is_struct(umat_out, Evision.UMat)

      # Re-setting the populated Ptr<cv::UMat> must also succeed
      feat2 = Evision.Detail.ImageFeatures.imageFeatures()
      feat2 = Evision.Detail.ImageFeatures.set_descriptors(feat2, umat_out)
      mat_back = Evision.Detail.ImageFeatures.get_descriptors(feat2) |> Evision.UMat.get()
      assert Evision.Mat.to_binary(mat_back) == Evision.Mat.to_binary(src)
    end
  end

  describe "overload guard specificity" do
    test "applyColorMap positional integer colormap is not shadowed by userColor Mat" do
      gray = Evision.Mat.full({16, 16}, 128, :u8)
      colored = Evision.applyColorMap(gray, Evision.Constant.cv_COLORMAP_TURBO())
      assert is_struct(colored, Evision.Mat)
      assert colored.shape == {16, 16, 3}
    end

    # Octree lives in ptcloud, which OpenCV builds only with video.
    @tag :video
    test "Octree.createWithDepth numeric size overload is not shadowed by pointCloud Mat" do
      octree = Evision.Octree.createWithDepth(4, 10.0)
      assert is_struct(octree, Evision.Octree)
    end

    @tag :dnn
    test "DNN.DictValue integer overload stays distinct from double overload" do
      dv_int = Evision.DNN.DictValue.dictValue(42)
      assert Evision.DNN.DictValue.isInt(dv_int)
      assert Evision.DNN.DictValue.getIntValue(dv_int) == 42

      dv_real = Evision.DNN.DictValue.dictValue(3.5)
      assert Evision.DNN.DictValue.isReal(dv_real)
      assert_in_delta Evision.DNN.DictValue.getRealValue(dv_real), 3.5, 1.0e-6
    end

    @tag :dnn
    test "DNN.Net.getLayer resolves layers by name and rejects unknown layer names" do
      net = Evision.DNN.Net.net()

      assert 1 ==
               Evision.DNN.Net.addLayerToPrev(
                 net,
                 "leaky",
                 "ReLU",
                 Evision.Constant.cv_32F(),
                 %{"negative_slope" => 0.5}
               )

      assert 2 ==
               Evision.DNN.Net.addLayer(
                 net,
                 "relu",
                 "ReLU",
                 Evision.Constant.cv_32F(),
                 %{}
               )

      leaky = Evision.DNN.Net.getLayer(net, "leaky")
      assert is_struct(leaky, Evision.DNN.Layer)
      assert Evision.DNN.Layer.get_name(leaky) == "leaky"
      assert Evision.DNN.Layer.get_type(leaky) == "ReLU"

      relu = Evision.DNN.Net.getLayer(net, "relu")
      assert is_struct(relu, Evision.DNN.Layer)
      assert Evision.DNN.Layer.get_name(relu) == "relu"

      relu_kw = Evision.DNN.Net.getLayer(self: net, layerName: "relu")
      assert is_struct(relu_kw, Evision.DNN.Layer)
      assert Evision.DNN.Layer.get_name(relu_kw) == "relu"

      # Legacy LayerId keyword call with a layer name string remains reachable.
      leaky_layer_id = Evision.DNN.Net.getLayer(self: net, layerId: "leaky")
      assert is_struct(leaky_layer_id, Evision.DNN.Layer)
      assert Evision.DNN.Layer.get_name(leaky_layer_id) == "leaky"

      assert {:error, _} = Evision.DNN.Net.getLayer(net, "nonexistent_layer")
    end

    @tag :dnn
    test "DNN.Net.getLayer resolves ONNX graph engine layers by id and by name" do
      net = Evision.DNN.readNetFromONNXBuffer(minimal_onnx_two_relu_model())
      names = Evision.DNN.Net.getLayerNames(net)
      assert "first_relu" in names
      assert "second_relu" in names

      for name <- ["first_relu", "second_relu"] do
        id = Evision.DNN.Net.getLayerId(net, name)
        assert id >= 0

        by_id = Evision.DNN.Net.getLayer(net, id)
        assert is_struct(by_id, Evision.DNN.Layer)
        assert Evision.DNN.Layer.get_name(by_id) == name

        by_name = Evision.DNN.Net.getLayer(net, name)
        assert is_struct(by_name, Evision.DNN.Layer)
        assert Evision.DNN.Layer.get_name(by_name) == name
      end

      assert {:error, _} = Evision.DNN.Net.getLayer(net, "nonexistent_layer")
    end

    test "FileStorage.write preserves int, float, bool, string, and Mat values" do
      write_flags = Bitwise.bor(Evision.Constant.cv_WRITE(), Evision.Constant.cv_MEMORY())
      fs = Evision.FileStorage.fileStorage("test.yml", write_flags)
      fs = Evision.FileStorage.write(fs, "an_int", 42)
      fs = Evision.FileStorage.write(fs, "a_float", 3.5)
      fs = Evision.FileStorage.write(fs, "a_bool", true)
      fs = Evision.FileStorage.write(fs, "a_str", "hello")
      mat = Evision.Mat.literal([[1.0, 2.0]], :f32)
      fs = Evision.FileStorage.write(fs, "a_mat", mat)
      yaml = Evision.FileStorage.releaseAndGetString(fs)

      assert yaml =~ "an_int: 42"
      assert yaml =~ "a_float: 3.5"
      assert yaml =~ "a_bool: true"
      assert yaml =~ "a_str: hello"
      assert yaml =~ "a_mat: !!opencv-matrix"
    end

    test "FileStorage.write stores true as a bool in JSON, not as the string \"true\"" do
      write_flags = Bitwise.bor(Evision.Constant.cv_WRITE(), Evision.Constant.cv_MEMORY())
      fs = Evision.FileStorage.fileStorage("test.json", write_flags)
      fs = Evision.FileStorage.write(fs, "a_bool", true)
      json = Evision.FileStorage.releaseAndGetString(fs)

      assert json =~ ~r/"a_bool":\s*1\b/
      refute json =~ ~s("true")
    end

    test "FileStorage.write keeps an atom other than true or false as a string" do
      write_flags = Bitwise.bor(Evision.Constant.cv_WRITE(), Evision.Constant.cv_MEMORY())
      fs = Evision.FileStorage.fileStorage("test.json", write_flags)
      fs = Evision.FileStorage.write(self: fs, name: "an_atom", val: :fast)
      json = Evision.FileStorage.releaseAndGetString(fs)

      assert json =~ ~r/"an_atom":\s*"fast"/
    end
  end

  describe "snake_case namespace functions" do
    test "Evision.bitwise_and, bitwise_or, bitwise_xor, and bitwise_not work with optional mask" do
      a = Evision.Mat.literal([[0b1100, 0b1010]], :u8)
      b = Evision.Mat.literal([[0b1010, 0b0110]], :u8)
      mask = Evision.Mat.literal([[255, 0]], :u8)

      res_and = Evision.bitwise_and(a, b)
      assert Evision.Mat.to_binary(res_and) == <<0b1000, 0b0010>>

      res_and_masked = Evision.bitwise_and(a, b, mask: mask)
      assert Evision.Mat.to_binary(res_and_masked) == <<0b1000, 0>>

      res_or = Evision.bitwise_or(a, b)
      assert Evision.Mat.to_binary(res_or) == <<0b1110, 0b1110>>

      res_xor = Evision.bitwise_xor(a, b)
      assert Evision.Mat.to_binary(res_xor) == <<0b0110, 0b1100>>

      res_not = Evision.bitwise_not(a)
      assert Evision.Mat.to_binary(res_not) == <<0b11110011, 0b11110101>>

      refute function_exported?(Evision, :orb_create, 0)
      refute function_exported?(Evision, :ORB_create, 0)
    end
  end

  defp minimal_onnx_two_relu_model do
    node1 = onnx_node(["x"], ["h"], "first_relu", "Relu")
    node2 = onnx_node(["h"], ["y"], "second_relu", "Relu")
    input = onnx_tensor_value_info("x", [1, 4])
    output = onnx_tensor_value_info("y", [1, 4])

    graph =
      IO.iodata_to_binary([
        pb_bytes(1, node1),
        pb_bytes(1, node2),
        pb_bytes(2, "tiny_relu"),
        pb_bytes(11, input),
        pb_bytes(12, output)
      ])

    opset = pb_varint(2, 13)

    IO.iodata_to_binary([
      pb_varint(1, 7),
      pb_bytes(7, graph),
      pb_bytes(8, opset)
    ])
  end

  defp onnx_node(inputs, outputs, name, op_type) do
    IO.iodata_to_binary([
      Enum.map(inputs, &pb_bytes(1, &1)),
      Enum.map(outputs, &pb_bytes(2, &1)),
      pb_bytes(3, name),
      pb_bytes(4, op_type)
    ])
  end

  defp onnx_tensor_value_info(name, dims) do
    shape = Enum.map(dims, fn d -> pb_bytes(1, pb_varint(1, d)) end)

    tensor_type =
      IO.iodata_to_binary([
        pb_varint(1, 1),
        pb_bytes(2, IO.iodata_to_binary(shape))
      ])

    IO.iodata_to_binary([
      pb_bytes(1, name),
      pb_bytes(2, pb_bytes(1, tensor_type))
    ])
  end

  defp pb_varint(field, val) when val >= 0 do
    IO.iodata_to_binary([
      encode_varint(Bitwise.bor(Bitwise.bsl(field, 3), 0)),
      encode_varint(val)
    ])
  end

  defp pb_bytes(field, bin) when is_binary(bin) do
    IO.iodata_to_binary([
      encode_varint(Bitwise.bor(Bitwise.bsl(field, 3), 2)),
      encode_varint(byte_size(bin)),
      bin
    ])
  end

  defp encode_varint(n) when n < 128, do: <<n>>

  defp encode_varint(n) do
    <<Bitwise.bor(Bitwise.band(n, 0x7F), 0x80), encode_varint(Bitwise.bsr(n, 7))::binary>>
  end
end
