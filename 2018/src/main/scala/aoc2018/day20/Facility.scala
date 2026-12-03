package aoc2018.day20

/** Build the undirected door graph by following every route the expression matches. */
def buildDoors(regex: Seq[Regex]): Map[Position, Set[Position]] =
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

/** The shortest-path distance, in doors, from the starting room to every reachable room. */
def distances(doors: Map[Position, Set[Position]]): Map[Position, Int] =
  val start = Position(0, 0)

  @scala.annotation.tailrec
  def bfs(frontier: Set[Position], visited: Map[Position, Int], distance: Int): Map[Position, Int] =
    if frontier.isEmpty then visited
    else
      val updated = frontier.foldLeft(visited)((acc, p) => acc.updated(p, distance))
      val next = frontier.flatMap(p => doors.getOrElse(p, Set.empty)).diff(updated.keySet)
      bfs(next, updated, distance + 1)
  end bfs

  bfs(Set(start), Map.empty, 0)
end distances
