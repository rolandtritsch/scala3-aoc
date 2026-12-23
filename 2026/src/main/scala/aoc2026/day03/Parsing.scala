package aoc2026.day03

import aoc2026.util.AocError

/** Parse the forest map into one tree flag per grid cell.
  *
  * Every row must have the same positive width and contain only trees (`#`) and ground (`.`).
  */
def parse(filename: String, input: String): Either[AocError, Forest] =
  val lines = input.linesIterator.zipWithIndex.map((line, index) => (line, index + 1)).toSeq
  lines.headOption match
    case None => Left(AocError.ParseError(filename, "expected at least one map row"))
    case Some((firstLine, firstNumber)) =>
      val width = firstLine.length
      if width == 0 then Left(AocError.ParseError(filename, s"line $firstNumber: map row is empty"))
      else
        checkRows(filename, lines, width)
          .flatMap(checked => parseRows(filename, checked).map(Forest.apply))
end parse

/** Reject rows that are ragged, contain whitespace, or use an unknown map symbol. */
private def checkRows(
    filename: String,
    lines: Seq[(String, Int)],
    width: Int,
): Either[AocError, Seq[(String, Int)]] =
  val uneven = lines.find((line, _) => line.length != width)
  val stray = lines
    .find((line, _) => line.exists(character => character != '#' && character != '.'))
  (uneven, stray) match
    case (Some((line, number)), _) => Left(
        AocError
          .ParseError(filename, s"line $number: map row length ${line.length}, expected $width")
      )
    case (None, Some((_, number))) =>
      Left(AocError.ParseError(filename, s"line $number: expected only '#' and '.'"))
    case (None, None) => Right(lines)
end checkRows

/** Translate every row into tree flags: `#` is a tree, `.` is ground. */
private def parseRows(
    filename: String,
    lines: Seq[(String, Int)],
): Either[AocError, Seq[Seq[Boolean]]] = lines
  .foldLeft[Either[AocError, Vector[Seq[Boolean]]]](Right(Vector.empty)) {
    case (acc, (line, number)) => acc.flatMap { rows =>
        val flags = line.map(_ == '#').toVector
        if flags.nonEmpty then Right(rows :+ flags)
        else Left(AocError.ParseError(filename, s"line $number: map row is empty"))
      }
  }
end parseRows
