package aoc2022.day24

import scala.annotation.tailrec

/** One-minute moves: wait in place, or step to an orthogonal neighbour. */
private val stepOffsets: Seq[(Int, Int)] = Seq((0, 0), (-1, 0), (1, 0), (0, -1), (0, 1))

/** Traversable cells one minute away from `position`, including `position` itself. */
private[day24] def neighbours(valley: Valley, position: Position): Seq[Position] =
  val candidates = stepOffsets.map { case (rowDelta, columnDelta) =>
    Position(position.row + rowDelta, position.column + columnDelta)
  }
  candidates.filter(candidate => isTraversable(valley, candidate))

/** Fewest minutes to travel from `from` at `startMinute` to `to`, if any.
  *
  * Breadth-first over (position, minute) layers: a state reached at minute `m` only depends on `m`
  * modulo the blizzard period, so revisiting a (position, phase) pair can never improve on the
  * earlier visit and is skipped.
  */
private[day24] def shortestPath(
    valley: Valley,
    masks: BlizzardMasks,
    from: Position,
    to: Position,
    startMinute: Int,
): Option[Int] =
  @tailrec
  def loop(frontier: Set[Position], minute: Int, visited: Set[(Position, Int)]): Option[Int] =
    if frontier.isEmpty then None
    else if frontier.contains(to) then Some(minute)
    else
      val nextMinute = minute + 1
      val phase = nextMinute % masks.period
      val occupied = masks.occupied(phase)
      val next = frontier.flatMap(position => neighbours(valley, position))
        .filterNot(occupied.contains).filterNot(position => visited.contains((position, phase)))
      loop(next, nextMinute, visited ++ next.map(position => (position, phase)))
  end loop
  loop(Set(from), startMinute, Set((from, startMinute % masks.period)))
end shortestPath
