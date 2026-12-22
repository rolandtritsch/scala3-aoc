package aoc2024.day04

/** Count every occurrence of XMAS in the word search, in all eight directions. */
def part1(search: WordSearch): Int = positions(search)
  .withFilter(position => letterAt(search, position).contains('X'))
  .map(position => countMatches(search, position)).sum

private val word = "XMAS"

private val directions: Seq[(Int, Int)] =
  Seq((-1, -1), (-1, 0), (-1, 1), (0, -1), (0, 1), (1, -1), (1, 0), (1, 1))

/** Number of the eight directions from `start` that spell XMAS. */
private def countMatches(search: WordSearch, start: Position): Int = directions
  .count((rowDelta, colDelta) => matches(search, start, rowDelta, colDelta))

/** Whether stepping from `start` along `(rowDelta, colDelta)` spells XMAS. */
private def matches(search: WordSearch, start: Position, rowDelta: Int, colDelta: Int): Boolean =
  word.indices.forall { index =>
    letterAt(search, Position(start.row + rowDelta * index, start.col + colDelta * index))
      .contains(word.charAt(index))
  }
