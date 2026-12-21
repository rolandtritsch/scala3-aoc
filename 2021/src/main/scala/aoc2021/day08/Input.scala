package aoc2021.day08

import aoc2021.util.AocError

/** The validated Day08 input: every display entry. */
final case class Input(entries: Seq[Entry])
end Input

/** Parse every line as `ten patterns | four output patterns`. */
def parse(filename: String, input: String): Either[AocError, Input] =
  val lines = input.linesIterator.toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one display entry"))
  else
    lines.zipWithIndex.foldLeft[Either[AocError, Seq[Entry]]](Right(Seq.empty)) {
      case (result, (line, index)) =>
        for
          entries <- result
          entry <- parseEntry(filename, line, index + 1)
        yield entries :+ entry
    }.map(Input.apply)
end parse

private def parseEntry(filename: String, line: String, lineNumber: Int): Either[AocError, Entry] =
  line.split("\\|", -1).map(_.trim) match
    case Array(patternsText, outputText) =>
      for
        patterns <- parsePatterns(filename, patternsText, lineNumber, "signal pattern")
        output <- parsePatterns(filename, outputText, lineNumber, "output digit")
        _ <- validateEntry(filename, patterns, output, lineNumber)
      yield Entry(patterns, output)
    case _ => Left(AocError.ParseError(filename, s"line $lineNumber: expected 'patterns | output'"))
end parseEntry

private def parsePatterns(
    filename: String,
    text: String,
    lineNumber: Int,
    label: String,
): Either[AocError, Seq[Pattern]] =
  val tokens = text.split("\\s+").toSeq.filter(_.nonEmpty)
  if tokens.isEmpty then
    Left(AocError.ParseError(filename, s"line $lineNumber: expected at least one $label"))
  else
    tokens.zipWithIndex.foldLeft[Either[AocError, Seq[Pattern]]](Right(Seq.empty)) {
      case (result, (token, index)) =>
        for
          patterns <- result
          pattern <- parsePattern(token).toRight(AocError.ParseError(
            filename,
            s"line $lineNumber: $label ${index + 1}: invalid signal pattern '$token'",
          ))
        yield patterns :+ pattern
    }
end parsePatterns

private def validateEntry(
    filename: String,
    patterns: Seq[Pattern],
    output: Seq[Pattern],
    lineNumber: Int,
): Either[AocError, Unit] =
  if patterns.length != 10 then
    Left(AocError.ParseError(
      filename,
      s"line $lineNumber: expected 10 signal patterns, found ${patterns.length}",
    ))
  else if patterns.distinct.length != patterns.length then
    Left(AocError.ParseError(filename, s"line $lineNumber: signal patterns must be distinct"))
  else if output.length != 4 then
    Left(
      AocError
        .ParseError(filename, s"line $lineNumber: expected 4 output digits, found ${output.length}")
    )
  else Right(())
end validateEntry
