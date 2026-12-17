defmodule Evision.ImdecodeBinaryTest do
  use ExUnit.Case, async: true

  defp solid_bgr(h, w, value) do
    Evision.Mat.from_binary(
      :binary.copy(<<value, value, value>>, h * w),
      :u8,
      h,
      w,
      3
    )
  end

  test "imdecodeanimation accepts binary and Mat buffers" do
    frame1 = solid_bgr(16, 16, 20)
    frame2 = solid_bgr(16, 16, 220)

    anim =
      Evision.Animation.animation()
      |> Evision.Animation.set_frames([frame1, frame2])
      |> Evision.Animation.set_durations([100, 150])

    encoded = Evision.imencodeanimation(".gif", anim)
    assert is_binary(encoded) and byte_size(encoded) > 0

    decoded = Evision.imdecodeanimation(encoded)
    assert %Evision.Animation{} = decoded
    assert length(Evision.Animation.get_frames(decoded)) == 2
    assert Evision.Animation.get_durations(decoded) == [100, 150]

    slice = Evision.imdecodeanimation(encoded, start: 1, count: 1)
    assert %Evision.Animation{} = slice
    assert length(Evision.Animation.get_frames(slice)) == 1

    named = Evision.imdecodeanimation(buf: encoded)
    assert %Evision.Animation{} = named
    assert length(Evision.Animation.get_frames(named)) == 2

    buf_mat = Evision.Mat.from_binary_by_shape(encoded, :u8, {1, byte_size(encoded)})
    from_mat = Evision.imdecodeanimation(buf_mat)
    assert %Evision.Animation{} = from_mat
    assert length(Evision.Animation.get_frames(from_mat)) == 2

    assert Evision.imdecodeanimation(<<>>) == false
    assert Evision.imdecodeanimation("not an animation") == false
  end

  test "imdecodeWithMetadata accepts binary and Mat buffers" do
    img = solid_bgr(8, 12, 64)
    encoded = Evision.imencode(".png", img)
    assert is_binary(encoded) and byte_size(encoded) > 0

    flags = Evision.Constant.cv_IMREAD_COLOR()

    {decoded, types, metadata} = Evision.imdecodeWithMetadata(encoded, flags)
    assert %Evision.Mat{shape: {8, 12, 3}} = decoded
    assert is_list(types)
    assert is_list(metadata)

    buf_mat = Evision.Mat.from_binary_by_shape(encoded, :u8, {1, byte_size(encoded)})
    {from_mat, _, _} = Evision.imdecodeWithMetadata(buf_mat, flags)
    assert %Evision.Mat{shape: {8, 12, 3}} = from_mat

    assert {:error, _} = Evision.imdecodeWithMetadata(<<>>, flags)

    assert {{:error, "empty matrix"}, [], []} =
             Evision.imdecodeWithMetadata("not an image", flags)
  end

  test "imdecodemulti accepts binary and Mat buffers" do
    img = solid_bgr(8, 10, 128)
    encoded = Evision.imencode(".png", img)
    assert is_binary(encoded) and byte_size(encoded) > 0

    flags = Evision.Constant.cv_IMREAD_COLOR()

    pages = Evision.imdecodemulti(encoded, flags)
    assert [%Evision.Mat{shape: {8, 10, 3}}] = pages

    ranged = Evision.imdecodemulti(encoded, flags, range: {0, 1})
    assert [%Evision.Mat{shape: {8, 10, 3}}] = ranged

    buf_mat = Evision.Mat.from_binary_by_shape(encoded, :u8, {1, byte_size(encoded)})
    from_mat = Evision.imdecodemulti(buf_mat, flags)
    assert [%Evision.Mat{shape: {8, 10, 3}}] = from_mat

    assert {:error, _} = Evision.imdecodemulti(<<>>, flags)
    assert Evision.imdecodemulti("not an image", flags) == false
  end
end
