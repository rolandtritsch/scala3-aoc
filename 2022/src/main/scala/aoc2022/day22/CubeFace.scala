package aoc2022.day22

/** A face's orientation in cube space: map-right, map-down, and outward normal axes. */
final case class CubeFace(right: CubeVector, down: CubeVector, normal: CubeVector)
end CubeFace
