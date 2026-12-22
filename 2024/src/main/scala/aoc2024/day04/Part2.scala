package aoc2024.day04

/** Count every X-MAS: two MAS pairs sharing a centre `A`, along both diagonals. */
def part2(search: WordSearch): Int = positions(search)
  .filter(position => letterAt(search, position).contains('A'))
  .count(position => isCrossMas(search, position))

/** Whether `centre` is an `A` flanked by MAS on both diagonals, each forwards or backwards. */
private def isCrossMas(search: WordSearch, centre: Position): Boolean =
  val upLeft = letterAt(search, Position(centre.row - 1, centre.col - 1))
  val downRight = letterAt(search, Position(centre.row + 1, centre.col + 1))
  val upRight = letterAt(search, Position(centre.row - 1, centre.col + 1))
  val downLeft = letterAt(search, Position(centre.row + 1, centre.col - 1))
  isMasPair(upLeft, downRight) && isMasPair(upRight, downLeft)
end isCrossMas

/** Whether the two opposite ends are `M` and `S` in either order. */
private def isMasPair(first: Option[Char], second: Option[Char]): Boolean =
  (first.contains('M') && second.contains('S')) || (first.contains('S') && second.contains('M'))
