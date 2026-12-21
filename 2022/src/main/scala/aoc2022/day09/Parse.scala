package aoc2022.day09

import aoc2022.util.AocError

/** Parse one motion per line, rejecting blank lines and malformed entries. */
def parse(filename: String, input: String): Either[AocError, Input] =
  val lines = input.linesIterator.map(_.trim).filter(_.nonEmpty).toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one motion"))
  else
    lines.zipWithIndex.foldLeft[Either[AocError, Seq[Motion]]](Right(Seq.empty)) {
      case (result, (line, index)) =>
        for
          motions <- result
          motion <- parseMotion(filename, line, index + 1)
        yield motions :+ motion
    }.map(Input(_))
end parse

private def parseDirection(char: Char): Option[Direction] = PartialFunction.condOpt(char) {
  case 'U' => Direction.Up
  case 'D' => Direction.Down
  case 'L' => Direction.Left
  case 'R' => Direction.Right
}
end parseDirection

private def parseMotion(filename: String, line: String, lineNumber: Int): Either[AocError, Motion] =
  line.split("\\s+").toSeq match
    case Seq(directionText, stepsText) =>
      for
        direction <- parseDirection(directionText.charAt(0)).filter(_ => directionText.length == 1)
          .toRight(
            AocError.ParseError(filename, s"line $lineNumber: unknown direction '$directionText'")
          )
        steps <- stepsText.toIntOption.filter(_ > 0).toRight(AocError.ParseError(
          filename,
          s"line $lineNumber: expected a positive step count: '$stepsText'",
        ))
      yield Motion(direction, steps)
    case _ => Left(
        AocError.ParseError(filename, s"line $lineNumber: expected '<direction> <steps>': '$line'")
      )
end parseMotion
