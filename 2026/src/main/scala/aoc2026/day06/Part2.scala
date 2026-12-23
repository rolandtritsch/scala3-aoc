package aoc2026.day06

import aoc2026.util.AocError

/** The coordinates the orientation method puts lights 1, 2, and 3 at. */
val referencePlacements: Seq[Placement] = Seq(
  Placement(lightId(1), Coordinate(47, 30)),
  Placement(lightId(2), Coordinate(29, 59)),
  Placement(lightId(3), Coordinate(56, 35)),
)

/** The light whose oriented coordinate the Elves ask for. */
val targetLight: LightId = lightId(2026)

/** The oriented coordinate of `target` once `placements` line the grid up.
  *
  * The lighting system flips and rotates the whole grid so that the placed lights land on their
  * coordinates. Those placements pick out the one square symmetry, plus the shift that carries it
  * there, that agrees with the wiring; the same orientation then places the target light.
  */
def part2(
    wiring: Wiring,
    placements: Seq[Placement],
    target: LightId,
): Either[AocError, Coordinate] =
  for
    layout <- layOut(wiring)
    orientation <- orientationOf(layout, placements)
    canonical <- layout.positions.get(target)
      .toRight(AocError.ValidationError(s"light ${lightIdValue(target)} is not in the wiring"))
  yield oriented(orientation, canonical)
end part2

/** The oriented coordinate of a coordinate in the grid's own frame. */
private def oriented(orientation: Orientation, canonical: Coordinate): Coordinate =
  offsetCoordinate(rotate(orientation.symmetry, canonical), orientation.shift)

/** The one orientation of the grid that agrees with every placement. */
private def orientationOf(
    layout: Layout,
    placements: Seq[Placement],
): Either[AocError, Orientation] =
  for
    first <- placements.headOption
      .toRight(AocError.ValidationError("expected at least one placed light"))
    canonical <- layout.positions.get(first.light)
      .toRight(AocError.ValidationError(s"light ${lightIdValue(first.light)} is not in the wiring"))
    orientation <- candidateOrientations(layout, placements, first, canonical) match
      case Seq(only) => Right(only)
      case Seq()     => Left(AocError.ValidationError("the placed lights do not match the wiring"))
      case many      =>
        Left(AocError.ValidationError(s"the placed lights leave ${many.size} orientations"))
  yield orientation
end orientationOf

/** Every orientation of the grid that puts all `placements` at their coordinates. */
private def candidateOrientations(
    layout: Layout,
    placements: Seq[Placement],
    first: Placement,
    canonical: Coordinate,
): Seq[Orientation] = Symmetry.values.toSeq.flatMap { symmetry =>
  val shift = coordinateOffset(rotate(symmetry, canonical), first.coordinate)
  val orientation = Orientation(symmetry, shift)
  Option.when(agrees(layout, placements, orientation))(orientation)
}
end candidateOrientations

/** Whether every placement lands where the orientation puts it. */
private def agrees(layout: Layout, placements: Seq[Placement], orientation: Orientation): Boolean =
  placements.forall(placement =>
    layout.positions.get(placement.light)
      .exists(canonical => oriented(orientation, canonical) == placement.coordinate)
  )
