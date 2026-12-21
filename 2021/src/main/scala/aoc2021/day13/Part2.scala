package aoc2021.day13

import aoc2021.util.AocError

private val Glyphs = Map(
  Seq("..##", "...#", "...#", "...#", "#..#", ".##.") -> 'J',
  Seq("###.", "#..#", "#..#", "###.", "#.#.", "#..#") -> 'R',
  Seq("####", "...#", "..#.", ".#..", "#...", "####") -> 'Z',
  Seq("###.", "#..#", "###.", "#..#", "#..#", "###.") -> 'B',
  Seq("#...", "#...", "#...", "#...", "#...", "####") -> 'L',
  Seq(".##.", "#..#", "#...", "#.##", "#..#", ".###") -> 'G',
  Seq("#..#", "#.#.", "##..", "#.#.", "#.#.", "#..#") -> 'K',
  Seq("#..#", "#..#", "####", "#..#", "#..#", "#..#") -> 'H',
)

/** Fold the paper completely, then decode the code shown as capital letters. */
def part2(input: Input): Either[AocError, String] =
  val folded = input.folds.foldLeft(input.dots)(foldDots)
  if folded.isEmpty then Left(AocError.ValidationError("Day13 folded paper contains no dots"))
  else decodeGlyphs(glyphs(folded))

private def decodeGlyphs(glyphs: Seq[Seq[String]]): Either[AocError, String] = glyphs
  .foldLeft[Either[AocError, String]](Right("")) {
    case (Right(code), glyph) => decodeGlyph(glyph).map(letter => code :+ letter)
    case (error @ Left(_), _) => error
  }

/** Split the drawn dots into glyphs separated by empty columns. */
private def glyphs(dots: Set[Point]): Seq[Seq[String]] =
  val minX = dots.map(_.x).min
  val maxX = dots.map(_.x).max
  val minY = dots.map(_.y).min
  val maxY = dots.map(_.y).max
  val occupied = (minX to maxX).filter(x => (minY to maxY).exists(y => dots.contains(Point(x, y))))
  columnRuns(occupied).map(run => renderGlyph(dots, run, minY, maxY))
end glyphs

/** Group adjacent column indices into contiguous runs, one per glyph. */
private def columnRuns(columns: Seq[Int]): Seq[Seq[Int]] = columns
  .foldLeft(Seq.empty[Seq[Int]]) { (runs, column) =>
    runs.lastOption match
      case Some(run) if run.lastOption.exists(_ + 1 == column) => runs.init :+ (run :+ column)
      case _                                                   => runs :+ Seq(column)
  }
end columnRuns

private def renderGlyph(dots: Set[Point], columns: Seq[Int], minY: Int, maxY: Int): Seq[String] =
  (minY to maxY)
    .map(y => columns.map(column => if dots.contains(Point(column, y)) then '#' else '.').mkString)

private def decodeGlyph(glyph: Seq[String]): Either[AocError, Char] = Glyphs.get(glyph)
  .toRight(AocError.ValidationError(s"Day13 folded paper contains an unrecognized glyph: ${glyph
      .mkString("/")}"))
