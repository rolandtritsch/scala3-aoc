package aoc2023.day13

/** Summarize every pattern's reflection line as columns left or 100 * rows above. */
def part1(patterns: Seq[Pattern]): Long = patterns.map(patternScore).sum

/** Score one pattern by its vertical or horizontal line of reflection. */
private def patternScore(pattern: Pattern): Int = verticalReflection(pattern)
  .getOrElse(horizontalReflection(pattern).map(rows => rows * 100).getOrElse(0))

/** Find the columns to the left of a vertical reflection line, if any. */
private def verticalReflection(pattern: Pattern): Option[Int] =
  val columns = patternWidth(pattern)
  (1 until columns).find(split => reflectsVertically(pattern, split))

/** Whether every column pair across the split matches within the grid. */
private def reflectsVertically(pattern: Pattern, split: Int): Boolean =
  val columns = patternWidth(pattern)
  val span = split.min(columns - split)
  (0 until patternHeight(pattern)).forall { row =>
    (0 until span)
      .forall(offset => pattern.rows(row)(split - 1 - offset) == pattern.rows(row)(split + offset))
  }
end reflectsVertically

/** Find the rows above a horizontal reflection line, if any. */
private def horizontalReflection(pattern: Pattern): Option[Int] =
  val rows = patternHeight(pattern)
  (1 until rows).find(split => reflectsHorizontally(pattern, split))

/** Whether every row pair across the split matches within the grid. */
private def reflectsHorizontally(pattern: Pattern, split: Int): Boolean =
  val rows = patternHeight(pattern)
  val span = split.min(rows - split)
  (0 until patternWidth(pattern)).forall { column =>
    (0 until span).forall { offset =>
      pattern.rows(split - 1 - offset)(column) == pattern.rows(split + offset)(column)
    }
  }
end reflectsHorizontally
