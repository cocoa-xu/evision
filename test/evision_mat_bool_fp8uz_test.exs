defmodule Evision.Mat.BoolFp8uzTest do
  use ExUnit.Case, async: true

  @all_bytes for byte <- 0..255, into: <<>>, do: <<byte>>

  describe "CV_Bool" do
    test "maps to {:bool, 8} and round-trips raw bytes" do
      bytes = <<0, 1, 1, 0>>

      for type <- [{:bool, 8}, :bool] do
        mat = Evision.Mat.from_binary_by_shape(bytes, type, {2, 2})
        assert mat.type == {:bool, 8}
        assert Evision.Mat.type(mat.ref) == {:bool, 8}
        assert Evision.Mat.depth(mat) == Evision.Constant.cv_Bool()
        assert Evision.Mat.raw_type(mat) == Evision.Constant.cv_BoolC1()
        assert Evision.Mat.to_binary(mat) == bytes
      end
    end

    test "supports multi-channel mats and constructors" do
      multi = Evision.Mat.from_binary(<<0, 1, 1, 1, 0, 0>>, :bool, 1, 2, 3)
      assert multi.type == {:bool, 8}
      assert multi.channels == 3
      assert Evision.Mat.raw_type(multi) == Evision.Constant.cv_BoolC3()
      assert Evision.Mat.to_binary(multi) == <<0, 1, 1, 1, 0, 0>>

      zeros = Evision.Mat.zeros({2, 3}, :bool)
      assert zeros.type == {:bool, 8}
      assert Evision.Mat.to_binary(zeros) == <<0, 0, 0, 0, 0, 0>>

      ones = Evision.Mat.ones({2, 2}, :bool)
      assert ones.type == {:bool, 8}
      assert Evision.Mat.to_binary(ones) == <<1, 1, 1, 1>>

      filled = Evision.Mat.full({2, 2}, 1, :bool)
      assert filled.type == {:bool, 8}
      assert Evision.Mat.to_binary(filled) == <<1, 1, 1, 1>>
    end

    test "Mat.at returns booleans and as_type converts to and from u8" do
      mat = Evision.Mat.from_binary_by_shape(<<0, 1, 2, 0>>, :bool, {4})
      assert Enum.map(0..3, &Evision.Mat.at(mat, &1)) == [false, true, true, false]
      assert Evision.countNonZero(mat) == 2

      from_u8 =
        Evision.Mat.from_binary_by_shape(<<0, 5, 0, 255>>, :u8, {4})
        |> Evision.Mat.as_type(:bool)

      assert from_u8.type == {:bool, 8}
      assert Enum.map(0..3, &Evision.Mat.at(from_u8, &1)) == [false, true, false, true]

      back_to_u8 = Evision.Mat.as_type(from_u8, :u8)
      assert back_to_u8.type == {:u, 8}
      assert Evision.Mat.to_binary(back_to_u8) == <<0, 1, 0, 1>>
    end
  end

  describe "CV_8F_E4M3FNUZ" do
    test "maps to {:f8_e4m3fnuz, 8} and round-trips raw bytes" do
      for type <- [{:f8_e4m3fnuz, 8}, :f8_e4m3fnuz] do
        mat = Evision.Mat.from_binary_by_shape(@all_bytes, type, {16, 16})
        assert mat.type == {:f8_e4m3fnuz, 8}
        assert Evision.Mat.type(mat.ref) == {:f8_e4m3fnuz, 8}
        assert Evision.Mat.depth(mat) == Evision.Constant.cv_8F_E4M3FNUZ()
        assert Evision.Mat.raw_type(mat) == Evision.Constant.cv_8F_E4M3FNUZC1()
        assert Evision.Mat.to_binary(mat) == @all_bytes
      end
    end

    test "supports multi-channel mats and constructors" do
      multi = Evision.Mat.from_binary(<<0x40, 0x48, 0xC0>>, :f8_e4m3fnuz, 1, 1, 3)
      assert multi.type == {:f8_e4m3fnuz, 8}
      assert multi.channels == 3
      assert Evision.Mat.raw_type(multi) == Evision.Constant.cv_8F_E4M3FNUZC3()
      assert Evision.Mat.to_binary(multi) == <<0x40, 0x48, 0xC0>>

      zeros = Evision.Mat.zeros({2, 2}, :f8_e4m3fnuz)
      assert zeros.type == {:f8_e4m3fnuz, 8}
      assert Evision.Mat.to_binary(zeros) == <<0, 0, 0, 0>>

      filled = Evision.Mat.full({2, 2}, 1.0, :f8_e4m3fnuz)
      assert filled.type == {:f8_e4m3fnuz, 8}
      assert Evision.Mat.to_binary(filled) == <<0x40, 0x40, 0x40, 0x40>>
    end

    test "f32 narrows without negative zero and saturates at 240.0" do
      narrowed =
        [0.0, -0.0, 1.0, 2.0, -1.0, 240.0, 300.0]
        |> Evision.Mat.literal(:f32)
        |> Evision.Mat.as_type(:f8_e4m3fnuz)
        |> Evision.Mat.to_binary()

      assert narrowed == <<0x00, 0x00, 0x40, 0x48, 0xC0, 0x7F, 0x7F>>
    end

    test "Mat.at and as_type(:f32) decode E4M3FNUZ values" do
      mat =
        Evision.Mat.from_binary_by_shape(
          <<0x00, 0x40, 0x48, 0xC0, 0x81, 0x7F>>,
          :f8_e4m3fnuz,
          {6}
        )

      assert Enum.map(0..5, &Evision.Mat.at(mat, &1)) == [
               0.0,
               1.0,
               2.0,
               -1.0,
               -0.0009765625,
               240.0
             ]

      decoded =
        Evision.Mat.from_binary_by_shape(@all_bytes, :f8_e4m3fnuz, {256})
        |> Evision.Mat.as_type(:f32)
        |> Evision.Mat.to_nx(Nx.BinaryBackend)

      assert Nx.to_number(decoded[0x00]) == 0.0
      assert Nx.to_number(decoded[0x40]) == 1.0
      assert Nx.to_number(decoded[0x7F]) == 240.0
      assert Nx.to_number(decoded[0xFF]) == -240.0
      assert Nx.to_number(Nx.is_nan(decoded[0x80])) == 1
    end
  end

  test "Structurise.to_compact_type maps new depth tuples" do
    assert Evision.Internal.Structurise.to_compact_type({:bool, 8}) == :bool
    assert Evision.Internal.Structurise.to_compact_type({:f8_e4m3fnuz, 8}) == :f8_e4m3fnuz
  end

  test "Mat.round, ceil, and floor work on bf16, f8_e4m3fn, and f8_e4m3fnuz" do
    for type <- [:bf16, :f8_e4m3fn, :f8_e4m3fnuz] do
      mat =
        [1.25, 1.5, -1.25, -1.5]
        |> Evision.Mat.literal(:f32)
        |> Evision.Mat.as_type(type)

      rounded = Evision.Mat.round(mat)
      ceiled = Evision.Mat.ceil(mat)
      floored = Evision.Mat.floor(mat)

      assert rounded.type == mat.type
      assert ceiled.type == mat.type
      assert floored.type == mat.type

      assert Enum.map(0..3, &Evision.Mat.at(rounded, &1)) == [1.0, 2.0, -1.0, -2.0]
      assert Enum.map(0..3, &Evision.Mat.at(ceiled, &1)) == [2.0, 2.0, -1.0, -1.0]
      assert Enum.map(0..3, &Evision.Mat.at(floored, &1)) == [1.0, 1.0, -2.0, -2.0]
    end
  end
end
