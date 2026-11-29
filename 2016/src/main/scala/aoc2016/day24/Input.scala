package aoc2016.day24

/** The parsed duct layout: rectangular open/wall cells and the numbered landmarks.
  *
  * Landmarks are ordered by label, so a landmark's index equals its label and the labels are
  * exactly `0` through `n - 1`.
  */
final case class Input(cells: Vector[Vector[Cell]], landmarks: Vector[Landmark])
