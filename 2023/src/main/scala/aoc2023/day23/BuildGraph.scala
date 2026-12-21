package aoc2023.day23

import scala.annotation.tailrec

/** Compress long, unbranched corridors between junctions into weighted edges.
  *
  * When `respectSlopes` is true, a move out of a slope tile follows its arrow; otherwise slopes
  * behave like ordinary path tiles.
  */
def buildGraph(trailMap: TrailMap, respectSlopes: Boolean): Graph =
  val junctions = junctionPositions(trailMap)
  val edges = junctions.map { junction =>
    val outgoing = legalMoves(trailMap, junction, respectSlopes)
      .flatMap(first => followCorridor(trailMap, respectSlopes, junctions, junction, first))
    junction -> outgoing
  }.toMap
  Graph(edges)
end buildGraph

/** Start, goal, and every open cell whose unconstrained degree is not two. */
private def junctionPositions(trailMap: TrailMap): Set[Position] =
  val branching = trailMap.tiles.collect {
    case (position, tile) if tile != Tile.Wall && undirectedDegree(trailMap, position) != 2 =>
      position
  }.toSet
  branching + trailMap.start + trailMap.goal
end junctionPositions

/** Number of open orthogonal neighbors, ignoring slope directions. */
private def undirectedDegree(trailMap: TrailMap, position: Position): Int =
  neighborPositions(trailMap, position).length

/** Every in-bounds, non-forest orthogonal neighbor. */
private def neighborPositions(trailMap: TrailMap, position: Position): Seq[Position] = allDirections
  .map(direction => step(position, direction)).filter(next => isOpen(trailMap, next))

/** Legal moves out of a position, optionally honouring a slope's forced arrow direction. */
private def legalMoves(
    trailMap: TrailMap,
    position: Position,
    respectSlopes: Boolean,
): Seq[Position] =
  if respectSlopes then
    tileAt(trailMap, position) match
      case Some(Tile.Slope(direction)) =>
        val destination = step(position, direction)
        if isOpen(trailMap, destination) then Seq(destination) else Seq.empty
      case Some(Tile.Path) => neighborPositions(trailMap, position)
      case Some(Tile.Wall) => Seq.empty
      case None            => Seq.empty
  else neighborPositions(trailMap, position)
end legalMoves

/** Follow the single unbranched corridor from one junction to the next. */
private def followCorridor(
    trailMap: TrailMap,
    respectSlopes: Boolean,
    junctions: Set[Position],
    origin: Position,
    first: Position,
): Option[Edge] =
  @tailrec
  def loop(previous: Position, current: Position, distance: Int): Option[Edge] =
    if junctions.contains(current) then Option.unless(current == origin)(Edge(current, distance))
    else
      legalMoves(trailMap, current, respectSlopes).filterNot(_ == previous) match
        case Seq(next) => loop(current, next, distance + 1)
        case _         => None
  end loop
  loop(origin, first, 1)
end followCorridor
