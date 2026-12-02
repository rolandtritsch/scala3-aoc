package aoc2018.day12

import aoc2018.util.AocError

/** A full puzzle input: the initial row of pots plus the set of spread notes. */
final case class Garden(initial: Seq[Pot], rules: Seq[Rule])

private val initialStatePrefix: String = "initial state: "

/** Parse the initial-state line and the following note lines into a garden. */
def parse(filename: String, input: String): Either[AocError, Garden] =
  val lines = input.linesIterator.toSeq
  lines.headOption match
    case None        => Left(AocError.ParseError(filename, "expected an 'initial state' line"))
    case Some(first) =>
      for
        initial <- parseInitialState(filename, first)
        rules <- parseRules(filename, lines.drop(1))
      yield Garden(initial, rules)
end parse

/** Parse the `initial state: ...` line into the ordered row of pots. */
private def parseInitialState(filename: String, line: String): Either[AocError, Seq[Pot]] =
  if !line.startsWith(initialStatePrefix) then
    Left(AocError.ParseError(filename, s"line 1: expected 'initial state: ...': $line"))
  else parsePotLine(filename, line.stripPrefix(initialStatePrefix), 1)

/** Parse the note lines, skipping the blank separator, into rules. */
private def parseRules(filename: String, lines: Seq[String]): Either[AocError, Seq[Rule]] =
  val notes = lines.zipWithIndex
    .collect { case (line, index) if line.trim.nonEmpty => (line.trim, index + 2) }
  if notes.isEmpty then Left(AocError.ParseError(filename, "expected at least one spread rule"))
  else
    notes.foldLeft[Either[AocError, Seq[Rule]]](Right(Seq.empty)) {
      case (acc, (line, lineNumber)) =>
        for
          rules <- acc
          rule <- parseRule(filename, line, lineNumber)
        yield rules :+ rule
    }
end parseRules
