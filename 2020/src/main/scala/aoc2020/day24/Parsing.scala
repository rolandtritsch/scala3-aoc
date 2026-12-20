package aoc2020.day24

import aoc2020.util.AocError

/** Parse one tile-flip direction path per non-empty line into validated direction sequences. */
def parse(filename: String, input: String): Either[AocError, Input] =
  val lines = input.linesIterator.zipWithIndex.map { case (rawLine, index) =>
    (rawLine.trim, index + 1)
  }.filter { case (line, _) => line.nonEmpty }.toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one tile path"))
  else
    lines.foldLeft[Either[AocError, Seq[Seq[Direction]]]](Right(Seq.empty)) {
      case (result, (line, lineNumber)) =>
        for
          paths <- result
          path <- parsePath(filename, lineNumber, line)
        yield paths :+ path
    }.map(Input(_))
end parse

private def parsePath(
    filename: String,
    lineNumber: Int,
    line: String,
): Either[AocError, Seq[Direction]] =
  @scala.annotation.tailrec
  def loop(index: Int, acc: Seq[Direction]): Either[AocError, Seq[Direction]] =
    if index >= line.length then Right(acc)
    else
      line.charAt(index) match
        case 'e'                    => loop(index + 1, acc :+ Direction.East)
        case 'w'                    => loop(index + 1, acc :+ Direction.West)
        case vertical @ ('n' | 's') => line.lift(index + 1) match
            case Some('e') =>
              val direction = if vertical == 'n' then Direction.NorthEast else Direction.SouthEast
              loop(index + 2, acc :+ direction)
            case Some('w') =>
              val direction = if vertical == 'n' then Direction.NorthWest else Direction.SouthWest
              loop(index + 2, acc :+ direction)
            case Some(other) => Left(AocError.ParseError(
                filename,
                s"line $lineNumber: character ${index +
                    2}: expected 'e' or 'w' after '$vertical', got '$other'",
              ))
            case None => Left(AocError.ParseError(
                filename,
                s"line $lineNumber: character ${index +
                    1}: '$vertical' must be followed by 'e' or 'w'",
              ))
        case other => Left(AocError.ParseError(
            filename,
            s"line $lineNumber: character ${index + 1}: expected a direction letter, got '$other'",
          ))
  end loop
  loop(0, Seq.empty)
end parsePath
