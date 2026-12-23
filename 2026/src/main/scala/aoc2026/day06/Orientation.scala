package aoc2026.day06

/** A symmetry plus the shift that puts the grid at the coordinates its placements assign. */
private[day06] final case class Orientation(symmetry: Symmetry, shift: Coordinate)
