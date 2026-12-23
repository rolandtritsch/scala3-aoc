package aoc2026.day06

import aoc2026.util.AocError

/** The ID of the light exactly in the middle of the square grid.
  *
  * The grid is the graph whose vertices are lights and whose edges are wires. A square grid has a
  * single middle light: the light with the smallest eccentricity, the greatest wire distance from
  * it to any other light.
  */
def part1(wiring: Wiring): Either[AocError, LightId] =
  val graph = adjacency(wiring)
  graph.keys.toSeq.headOption match
    case None        => Left(AocError.ValidationError("the wiring has no lights"))
    case Some(start) =>
      if distances(graph, start).size != graph.size then
        Left(AocError.ValidationError("the wiring does not connect every light"))
      else middleLight(graph)
end part1

/** The one light with the smallest eccentricity, or an error when no light is the unique middle. */
private def middleLight(graph: Map[LightId, Set[LightId]]): Either[AocError, LightId] =
  val eccentricities = graph.keys.toSeq.map(light => (light, distances(graph, light).values.max))
  val radius = eccentricities.map((_, eccentricity) => eccentricity).min
  eccentricities.withFilter((_, eccentricity) => eccentricity == radius).map(_._1) match
    case Seq(center) => Right(center)
    case centers     =>
      Left(AocError.ValidationError(s"expected one middle light, found ${centers.size}"))
end middleLight
