package aoc2023.day21

/** Number of garden plots reachable in exactly 64 steps. */
def part1(garden: Garden): Int = reachableCount(garden, 64)

/** Count the plots reachable in exactly the given number of steps. */
def reachableCount(garden: Garden, steps: Int): Int = reachable(garden, steps, Set(garden.start))
  .size

/** Expand the reachable set one step at a time until no steps remain. */
@annotation.tailrec
private def reachable(garden: Garden, remaining: Int, positions: Set[Position]): Set[Position] =
  if remaining == 0 then positions
  else reachable(garden, remaining - 1, positions.flatMap(neighbours(garden, _)))

/** The in-bounds garden plots one orthogonal step from the position. */
private def neighbours(garden: Garden, position: Position): Set[Position] = Seq(
  Position(position.row - 1, position.column),
  Position(position.row + 1, position.column),
  Position(position.row, position.column - 1),
  Position(position.row, position.column + 1),
).filter(isPlot(garden, _)).toSet
end neighbours
