defmodule Evision.PolymorphicFeatures.Test do
  use ExUnit.Case

  @tag :video
  test "SLAM.VisualOdometry.create accepts BFMatcher and FlannBasedMatcher subclasses" do
    orb = Evision.ORB.create()
    bf = Evision.BFMatcher.create()

    cam =
      Evision.Mat.literal(
        [
          [500.0, 0.0, 32.0],
          [0.0, 500.0, 32.0],
          [0.0, 0.0, 1.0]
        ],
        :f64
      )

    assert %Evision.SLAM.VisualOdometry{} = Evision.SLAM.VisualOdometry.create(orb, bf, cam)

    if Code.ensure_loaded?(Evision.FlannBasedMatcher) do
      flann = Evision.FlannBasedMatcher.create()
      assert %Evision.SLAM.VisualOdometry{} = Evision.SLAM.VisualOdometry.create(orb, flann, cam)
    end
  end

  @tag :video
  test "SLAM.VisualOdometry.create still rejects unrelated structs as matcher" do
    orb = Evision.ORB.create()
    cam = Evision.Mat.eye(3, :f64)

    assert_raise ArgumentError, fn ->
      Evision.SLAM.VisualOdometry.create(orb, cam, cam)
    end
  end
end
