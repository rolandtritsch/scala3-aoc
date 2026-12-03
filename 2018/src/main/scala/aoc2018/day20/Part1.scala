package aoc2018.day20

/** @return the largest number of doors on a shortest path from the starting room to any room. */
def part1(regex: Seq[Regex]): Int =
  val doors = buildDoors(regex)
  maxDistance(doors)

/** Build the undirected door graph by following every route the expression matches. */
private def buildDoors(regex: Seq[Regex]): Map[Position, Set[Position]] =
  walk(regex, Set(Position(0, 0)), Map.empty)._2

/** Follow a sequence of atoms from a set of current positions, returning the reachable end
  * positions and the accumulated door graph.
  */
private def walk(
    regex: Seq[Regex],
    positions: Set[Position],
    doors: Map[Position, Set[Position]],
): (Set[Position], Map[Position, Set[Position]]) = regex
  .foldLeft((positions, doors)) { case ((pos, d), atom) =>
    atom match
      case Regex.Move(direction) => moveAll(pos, direction, d)
      case Regex.Group(options)  =>
        val (endPositions, allDoors) = options
          .foldLeft((Set.empty[Position], d)) { case ((ends, dd), option) =>
            val (endPos, dd2) = walk(option, pos, dd)
            (ends ++ endPos, dd2)
          }
        (endPositions, allDoors)
  }
end walk

private def moveAll(
    positions: Set[Position],
    direction: Direction,
    doors: Map[Position, Set[Position]],
): (Set[Position], Map[Position, Set[Position]]) = positions
  .foldLeft((Set.empty[Position], doors)) { case ((next, d), p) =>
    val q = move(p, direction)
    (next + q, addDoor(d, p, q))
  }
end moveAll

private def move(position: Position, direction: Direction): Position = direction match
  case Direction.North => Position(position.x, position.y + 1)
  case Direction.South => Position(position.x, position.y - 1)
  case Direction.East  => Position(position.x + 1, position.y)
  case Direction.West  => Position(position.x - 1, position.y)

private def addDoor(
    doors: Map[Position, Set[Position]],
    from: Position,
    to: Position,
): Map[Position, Set[Position]] =
  val withFrom = doors.updated(from, doors.getOrElse(from, Set.empty) + to)
  withFrom.updated(to, withFrom.getOrElse(to, Set.empty) + from)
end addDoor

/** The maximum breadth-first distance from the starting room. */
private def maxDistance(doors: Map[Position, Set[Position]]): Int =
  val start = Position(0, 0)

  @scala.annotation.tailrec
  def bfs(frontier: Set[Position], visited: Set[Position], distance: Int): Int =
    if frontier.isEmpty then distance - 1
    else
      val next = frontier.flatMap(p => doors.getOrElse(p, Set.empty)).diff(visited)
      bfs(next, visited ++ frontier, distance + 1)

  bfs(Set(start), Set.empty, 0)
end maxDistance
