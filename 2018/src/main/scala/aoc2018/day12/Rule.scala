package aoc2018.day12

import aoc2018.util.AocError

/** A spread note: a five-pot window and whether its center pot grows a plant next generation. */
final case class Rule(pattern: Seq[Pot], result: Pot)

/** Parse a note line of the form `LLCRR => N` into a rule. */
def parseRule(filename: String, line: String, lineNumber: Int): Either[AocError, Rule] =
  line.split(" => ", 2) match
    case Array(left, right) =>
      for
        pattern <- parsePattern(filename, left, lineNumber)
        result <- parseResult(filename, right, lineNumber)
      yield Rule(pattern, result)
    case _ => Left(AocError.ParseError(filename, s"line $lineNumber: expected 'LLCRR => N': $line"))
end parseRule

/** Parse the five-pot left side of a rule. */
private def parsePattern(
    filename: String,
    raw: String,
    lineNumber: Int,
): Either[AocError, Seq[Pot]] =
  if raw.length != 5 then
    Left(AocError.ParseError(filename, s"line $lineNumber: expected a five-pot pattern: $raw"))
  else parsePotLine(filename, raw, lineNumber)
end parsePattern

/** Parse the single-pot right side of a rule. */
private def parseResult(filename: String, raw: String, lineNumber: Int): Either[AocError, Pot] =
  raw match
    case "#" => Right(Pot.Plant)
    case "." => Right(Pot.Empty)
    case _   => Left(AocError.ParseError(filename, s"line $lineNumber: expected '#' or '.': $raw"))
