package aoc2018.day12

import aoc2018.util.AocError

/** Whether a pot currently contains a plant. */
enum Pot:
  case Plant
  case Empty
end Pot

/** Translate a single pot character into its domain value. */
def parsePotChar(filename: String, c: Char, lineNumber: Int): Either[AocError, Pot] = c match
  case '#' => Right(Pot.Plant)
  case '.' => Right(Pot.Empty)
  case _   => Left(AocError.ParseError(filename, s"line $lineNumber: expected '#' or '.': $c"))

/** Translate a run of pot characters into their domain values in order. */
def parsePotLine(filename: String, raw: String, lineNumber: Int): Either[AocError, Seq[Pot]] = raw
  .foldLeft[Either[AocError, Seq[Pot]]](Right(Seq.empty)) { (acc, c) =>
    for
      pots <- acc
      pot <- parsePotChar(filename, c, lineNumber)
    yield pots :+ pot
  }
end parsePotLine
