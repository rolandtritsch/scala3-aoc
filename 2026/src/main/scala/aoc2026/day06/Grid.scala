package aoc2026.day06

import aoc2026.util.AocError

/** Reconstruct every light's axis indices from the wiring alone.
  *
  * A grid graph's four corners are its only lights with two wires. Taking one corner as the origin
  * and its two neighbouring corners as the ends of the grid's axes fixes a frame: in a `width` by
  * `height` grid, a light at `(x, y)` is at wire distance `x + y` from the origin, `width - x + y`
  * from the first axis corner, and `x + height - y` from the second axis corner. Solving those
  * distances for `x` and `y` places every light, and re-checking the wires against the coordinates
  * rejects a manual that does not describe a square grid.
  */
def layOut(wiring: Wiring): Either[AocError, Layout] =
  val graph = adjacency(wiring)
  for
    corners <- cornerLights(graph)
    origin = corners.minBy(lightIdValue)
    fromOrigin = distances(graph, origin)
    _ <- Either.cond(
      fromOrigin.size == graph.size,
      (),
      AocError.ValidationError("the wiring does not connect every light"),
    )
    ends <- axisEnds(corners, origin, fromOrigin)
    positions <- placeLights(graph, fromOrigin, ends)
    _ <- checkCoordinates(positions)
    _ <- checkWires(wiring, positions)
  yield Layout(positions)
end layOut

/** The origin corner's two neighbouring corners, which end the grid's two axes. */
private final case class AxisEnds(first: LightId, width: Int, second: LightId, height: Int)

/** The four corner lights: the only lights with exactly two wires. */
private def cornerLights(graph: Map[LightId, Set[LightId]]): Either[AocError, Seq[LightId]] =
  val corners = graph.collect { case (light, neighbours) if neighbours.size == 2 => light }.toSeq
    .sortBy(lightIdValue)
  Either.cond(
    corners.size == 4,
    corners,
    AocError.ValidationError(s"expected four corner lights, found ${corners.size}"),
  )
end cornerLights

/** The axis corners beside `origin`, with the length of the axis each one ends.
  *
  * Sort the other corners by their wire distance from the origin; the far one is the opposite
  * corner, so its distance must be the sum of the two axis lengths.
  */
private def axisEnds(
    corners: Seq[LightId],
    origin: LightId,
    fromOrigin: Map[LightId, Int],
): Either[AocError, AxisEnds] =
  val others = corners.filterNot(_ == origin).sortBy(corner => fromOrigin.getOrElse(corner, 0))
  others match
    case Seq(first, second, opposite) =>
      val width = fromOrigin.getOrElse(first, 0)
      val height = fromOrigin.getOrElse(second, 0)
      Either.cond(
        width + height == fromOrigin.getOrElse(opposite, 0),
        AxisEnds(first, width, second, height),
        AocError.ValidationError("the wiring is not a square grid"),
      )
    case _ => Left(AocError.ValidationError("expected exactly three corners besides the origin"))
end axisEnds

/** Every light's axis indices, measured from the origin corner and the two axis corners. */
private def placeLights(
    graph: Map[LightId, Set[LightId]],
    fromOrigin: Map[LightId, Int],
    ends: AxisEnds,
): Either[AocError, Map[LightId, Coordinate]] =
  val fromFirst = distances(graph, ends.first)
  val fromSecond = distances(graph, ends.second)
  graph.keys.toSeq.foldLeft[Either[AocError, Map[LightId, Coordinate]]](Right(Map.empty)) {
    (acc, light) =>
      for
        positions <- acc
        originDistance <- distanceFrom(fromOrigin, light)
        firstDistance <- distanceFrom(fromFirst, light)
        secondDistance <- distanceFrom(fromSecond, light)
        x <- axisIndex(ends.width, firstDistance, originDistance)
        y <- axisIndex(ends.height, secondDistance, originDistance)
      yield positions.updated(light, Coordinate(x, y))
  }
end placeLights

/** One light's wire distance, or an error when it was not reached from the search's start. */
private def distanceFrom(reached: Map[LightId, Int], light: LightId): Either[AocError, Int] =
  reached.get(light)
    .toRight(AocError.ValidationError(s"light ${lightIdValue(light)} is unreachable"))

/** One light's axis index, solved from its distances to the origin and the axis's far corner.
  *
  * A light at index `index` in a `size`-step grid is `index` wires from the origin corner and
  * `size - index` wires from the far corner, so `index = (size - (fromEnd - fromOrigin)) / 2`. A
  * half-integer or out-of-range index means the wiring is not a grid.
  */
private def axisIndex(size: Int, fromEnd: Int, fromOrigin: Int): Either[AocError, Int] =
  val numerator = size - (fromEnd - fromOrigin)
  Option.when(numerator % 2 == 0)(numerator / 2).filter(index => index >= 0 && index <= size)
    .toRight(AocError.ValidationError("the wiring is not a square grid"))

/** Check that no two lights were placed at the same coordinate. */
private def checkCoordinates(positions: Map[LightId, Coordinate]): Either[AocError, Unit] =
  val distinct = positions.values.toSet.size == positions.size
  Either.cond(distinct, (), AocError.ValidationError("two lights share the same grid coordinate"))

/** Re-check every wire against the computed coordinates: each joins lights one step apart. */
private def checkWires(
    wiring: Wiring,
    positions: Map[LightId, Coordinate],
): Either[AocError, Unit] = wiring.connections
  .foldLeft[Either[AocError, Unit]](Right(())) { case (acc, connection) =>
    acc.flatMap(_ => checkConnection(positions, connection))
  }
end checkWires

/** Check that one wire joins two lights whose coordinates are one grid step apart. */
private def checkConnection(
    positions: Map[LightId, Coordinate],
    connection: Connection,
): Either[AocError, Unit] =
  for
    first <- positions.get(connection.first).toRight(unplaced(connection.first))
    second <- positions.get(connection.second).toRight(unplaced(connection.second))
    _ <- Either.cond(
      math.abs(first.x - second.x) + math.abs(first.y - second.y) == 1,
      (),
      notAdjacent(connection),
    )
  yield ()
end checkConnection

/** The error for a wire whose lights are not one grid step apart. */
private def notAdjacent(connection: Connection): AocError =
  val first = lightIdValue(connection.first)
  val second = lightIdValue(connection.second)
  AocError.ValidationError(s"lights $first and $second are not adjacent in the grid")

/** The error for a wired light that the reconstruction left without a coordinate. */
private def unplaced(light: LightId): AocError =
  val message = s"light ${lightIdValue(light)} has no grid coordinate"
  AocError.ValidationError(message)
