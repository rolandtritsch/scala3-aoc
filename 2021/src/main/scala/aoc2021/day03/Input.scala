package aoc2021.day03

import aoc2021.util.AocError

/** The validated Day03 input: every report number shares one width. */
final case class Input(numbers: Seq[BinaryNumber], width: Int)
end Input

/** Parse every line as a binary number of one consistent width. */
def parse(filename: String, input: String): Either[AocError, Input] =
  val lines = input.linesIterator.toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one binary number"))
  else
    lines.zipWithIndex.foldLeft[Either[AocError, Seq[BinaryNumber]]](Right(Seq.empty)) {
      case (result, (line, index)) =>
        for
          numbers <- result
          number <- parseBinaryNumber(line).toRight(AocError.ParseError(
            filename,
            s"line ${index + 1}: expected a non-empty binary number, found '$line'",
          ))
        yield numbers :+ number
    }.flatMap(numbers => validateWidths(filename, numbers))
end parse

/** Require every number to be non-empty and to have the same width as the first. */
private def validateWidths(filename: String, numbers: Seq[BinaryNumber]): Either[AocError, Input] =
  numbers.headOption match
    case None        => Left(AocError.ParseError(filename, "expected at least one binary number"))
    case Some(first) =>
      val width = binaryNumberWidth(first)
      numbers.zipWithIndex.find((number, _) => binaryNumberWidth(number) != width) match
        case Some((number, index)) => Left(AocError.ParseError(
            filename,
            s"line ${index + 1}: expected width $width, found ${binaryNumberWidth(number)}",
          ))
        case None => Right(Input(numbers, width))
end validateWidths
