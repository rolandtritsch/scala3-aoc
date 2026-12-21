package aoc2021.day18

import aoc2021.util.AocError

/** Parse one snailfish number per non-blank line. */
def parse(filename: String, input: String): Either[AocError, Seq[SnailfishNumber]] =
  val lines = input.linesIterator.map(_.trim).filter(_.nonEmpty).toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "no snailfish numbers found"))
  else
    lines.foldLeft[Either[AocError, Seq[SnailfishNumber]]](Right(Seq.empty)) { (parsed, line) =>
      for
        numbers <- parsed
        number <- parseLine(filename, line)
      yield numbers :+ number
    }
end parse

private def parseLine(filename: String, line: String): Either[AocError, SnailfishNumber] =
  parseAt(filename, line.toIndexedSeq, 0).flatMap { case (number, next) =>
    if next == line.length then Right(number)
    else Left(AocError.ParseError(filename, s"unexpected trailing input at position $next"))
  }

private def parseAt(
    filename: String,
    chars: IndexedSeq[Char],
    index: Int,
): Either[AocError, (SnailfishNumber, Int)] =
  if index >= chars.length then
    Left(AocError.ParseError(filename, s"unexpected end of input at position $index"))
  else
    chars(index) match
      case '[' =>
        for
          (left, afterLeft) <- parseAt(filename, chars, index + 1)
          afterComma <- expect(filename, chars, afterLeft, ',')
          (right, afterRight) <- parseAt(filename, chars, afterComma)
          afterClose <- expect(filename, chars, afterRight, ']')
        yield (SnailfishNumber.Pair(left, right), afterClose)
      case c if c.isDigit =>
        val digits = chars.drop(index).takeWhile(_.isDigit)
        digits.mkString.toIntOption match
          case Some(value) => Right((SnailfishNumber.Regular(value), index + digits.length))
          case None => Left(AocError.ParseError(filename, s"invalid number at position $index"))
      case c => Left(AocError.ParseError(filename, s"unexpected character '$c' at position $index"))
end parseAt

private def expect(
    filename: String,
    chars: IndexedSeq[Char],
    index: Int,
    expected: Char,
): Either[AocError, Int] =
  if index < chars.length && chars(index) == expected then Right(index + 1)
  else Left(AocError.ParseError(filename, s"expected '$expected' at position $index"))
end expect
