package aoc2020.day10

import aoc2020.util.AocError

/** All adapter ratings read from the input. */
final case class Input(adapters: Seq[Joltage])

/** Parse every trimmed line as a positive adapter rating; at least one adapter is required. */
def parse(filename: String, input: String): Either[AocError, Input] = input.linesIterator
  .zipWithIndex
  .foldLeft[Either[AocError, Seq[Joltage]]](Right(Seq.empty)) { case (result, (rawLine, index)) =>
    val lineNumber = index + 1
    val line = rawLine.trim
    for
      adapters <- result
      adapter <- parseJoltage(filename, line, lineNumber)
    yield adapters :+ adapter
  }.flatMap { adapters =>
    if adapters.isEmpty then
      Left(AocError.ParseError(filename, "expected at least one adapter rating"))
    else Right(Input(adapters))
  }
end parse

private def parseJoltage(
    filename: String,
    line: String,
    lineNumber: Int,
): Either[AocError, Joltage] =
  if line.isEmpty then Left(AocError.ParseError(filename, s"line $lineNumber: empty line"))
  else if !line.forall(isAsciiDigit) then
    Left(
      AocError.ParseError(filename, s"line $lineNumber: expected a positive integer, got \"$line\"")
    )
  else
    line.toIntOption.toRight(
      AocError.ParseError(filename, s"line $lineNumber: adapter rating is out of range: \"$line\"")
    ).flatMap { value =>
      if value > 0 then Right(joltage(value))
      else Left(AocError.ParseError(filename, s"line $lineNumber: adapter rating must be positive"))
    }
end parseJoltage

private def isAsciiDigit(symbol: Char): Boolean = symbol >= '0' && symbol <= '9'

/** Reject duplicate ratings and gaps too wide for an adapter to bridge. */
def validate(filename: String, input: Input): Either[AocError, Input] =
  val ratings = input.adapters.map(joltageValue).sorted
  val duplicate = ratings.groupBy(identity)
    .collectFirst { case (value, copies) if copies.size > 1 => value }
  duplicate match
    case Some(value) =>
      Left(AocError.ValidationError(s"$filename: duplicate adapter rating $value"))
    case None =>
      val chain = 0 +: ratings
      chain.zip(chain.drop(1)).collectFirst {
        case (lower, higher) if higher - lower > 3 => (lower, higher)
      } match
        case Some((lower, higher)) => Left(
            AocError
              .ValidationError(s"$filename: no adapter bridges the gap from $lower to $higher")
          )
        case None => Right(input)
end validate
