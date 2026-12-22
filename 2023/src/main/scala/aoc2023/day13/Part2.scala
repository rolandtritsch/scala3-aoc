package aoc2023.day13

/** Summarize every pattern after fixing its one smudge as columns left or 100 * rows above. */
def part2(patterns: Seq[Pattern]): Long = patterns.map(smudgedPatternScore).sum

/** Score one pattern by the reflection line that matches every cell except one smudge. */
private def smudgedPatternScore(pattern: Pattern): Int = verticalSmudge(pattern)
  .getOrElse(horizontalSmudge(pattern).map(rows => rows * 100).getOrElse(0))

/** Find the columns left of a vertical reflection line with exactly one mismatched pair. */
private def verticalSmudge(pattern: Pattern): Option[Int] =
  val columns = patternWidth(pattern)
  (1 until columns).find(split => verticalMismatches(pattern, split) == 1)

/** Count mismatched cell pairs across a vertical split within the grid. */
private def verticalMismatches(pattern: Pattern, split: Int): Int =
  val columns = patternWidth(pattern)
  val span = split.min(columns - split)
  (0 until patternHeight(pattern)).map { row =>
    (0 until span)
      .count(offset => pattern.rows(row)(split - 1 - offset) != pattern.rows(row)(split + offset))
  }.sum
end verticalMismatches

/** Find the rows above a horizontal reflection line with exactly one mismatched pair. */
private def horizontalSmudge(pattern: Pattern): Option[Int] =
  val rows = patternHeight(pattern)
  (1 until rows).find(split => horizontalMismatches(pattern, split) == 1)

/** Count mismatched cell pairs across a horizontal split within the grid. */
private def horizontalMismatches(pattern: Pattern, split: Int): Int =
  val rows = patternHeight(pattern)
  val span = split.min(rows - split)
  (0 until patternWidth(pattern)).map { column =>
    (0 until span).count { offset =>
      pattern.rows(split - 1 - offset)(column) != pattern.rows(split + offset)(column)
    }
  }.sum
end horizontalMismatches
