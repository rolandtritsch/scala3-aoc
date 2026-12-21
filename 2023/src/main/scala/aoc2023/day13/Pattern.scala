package aoc2023.day13

/** One rectangular grid of ash ('.') and rock ('#') cells. */
case class Pattern(rows: Vector[String])
end Pattern

/** Number of columns in the pattern. */
def patternWidth(pattern: Pattern): Int = pattern.rows.headOption.map(_.length).getOrElse(0)

/** Number of rows in the pattern. */
def patternHeight(pattern: Pattern): Int = pattern.rows.length
