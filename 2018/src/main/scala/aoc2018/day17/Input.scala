package aoc2018.day17

import aoc2018.util.AocError

/** The parsed scan: the clay veins plus the scan's vertical extent, which bounds part 1's count. */
final case class Input(veins: Seq[Vein], minY: Int, maxY: Int)

private val VerticalPattern = """x=(\d+),\s*y=(\d+)\.\.(\d+)""".r
private val HorizontalPattern = """y=(\d+),\s*x=(\d+)\.\.(\d+)""".r

/** Parse the scan's `x=..., y=..1..` and `y=..., x=..1..` clay veins, tracking the scan data's
  * minimum and maximum y coordinates (used to ignore tiles above the first clay and below the
  * last).
  */
def parse(filename: String, input: String): Either[AocError, Input] =
  val lines = input.linesIterator.map(_.trim).filter(_.nonEmpty).toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one clay vein"))
  else
    lines.zipWithIndex.foldLeft[Either[AocError, (Seq[Vein], Int, Int)]](Right(
      (Seq.empty, Int.MaxValue, Int.MinValue)
    )) { case (acc, (line, index)) =>
      for
        (veins, minY, maxY) <- acc
        vein <- parseVein(filename, line, index + 1)
      yield
        val (from, to) = veinRange(vein)
        (veins :+ vein, minY min from, maxY max to)
    }.map { case (veins, minY, maxY) => Input(veins, minY, maxY) }
  end if
end parse

private def veinRange(vein: Vein): (Int, Int) = vein match
  case Vein.Vertical(_, yFrom, yTo) => (yFrom, yTo)
  case Vein.Horizontal(y, _, _)     => (y, y)

private def parseVein(filename: String, line: String, lineNumber: Int): Either[AocError, Vein] =
  line match
    case VerticalPattern(xRaw, yFromRaw, yToRaw) =>
      for
        x <- nonNegativeInt(filename, "x", xRaw, lineNumber)
        yFrom <- nonNegativeInt(filename, "y range start", yFromRaw, lineNumber)
        yTo <- nonNegativeInt(filename, "y range end", yToRaw, lineNumber)
      yield Vein.Vertical(x, yFrom min yTo, yFrom max yTo)
    case HorizontalPattern(yRaw, xFromRaw, xToRaw) =>
      for
        y <- nonNegativeInt(filename, "y", yRaw, lineNumber)
        xFrom <- nonNegativeInt(filename, "x range start", xFromRaw, lineNumber)
        xTo <- nonNegativeInt(filename, "x range end", xToRaw, lineNumber)
      yield Vein.Horizontal(y, xFrom min xTo, xFrom max xTo)
    case _ => Left(
        AocError
          .ParseError(filename, s"line $lineNumber: expected 'x=N, y=A..B' or 'y=N, x=A..B': $line")
      )
end parseVein

private def nonNegativeInt(
    filename: String,
    field: String,
    raw: String,
    lineNumber: Int,
): Either[AocError, Int] = raw.toIntOption.filter(_ >= 0).toRight(
  AocError.ParseError(filename, s"line $lineNumber: $field must be a non-negative integer: $raw")
)
end nonNegativeInt
