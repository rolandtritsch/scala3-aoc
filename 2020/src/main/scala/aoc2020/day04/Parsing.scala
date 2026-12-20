package aoc2020.day04

import aoc2020.util.AocError

private val emptyState: ParseState = ParseState(Seq.empty, Map.empty)

/** Parse blank-line-separated passports of whitespace-separated key:value pairs. */
def parse(filename: String, input: String): Either[AocError, Input] = input.linesIterator
  .zipWithIndex
  .foldLeft[Either[AocError, ParseState]](Right(emptyState)) { case (result, (rawLine, index)) =>
    val line = rawLine.trim
    for
      state <- result
      next <-
        if line.isEmpty then finishPassport(state) else parseLine(filename, line, index + 1, state)
    yield next
  }.flatMap(finishPassport).flatMap { state =>
    if state.passports.isEmpty then
      Left(AocError.ParseError(filename, "expected at least one passport"))
    else Right(Input(state.passports))
  }
end parse

private def finishPassport(state: ParseState): Either[AocError, ParseState] =
  if state.current.isEmpty then Right(state)
  else
    val completed = Passport(state.current)
    Right(ParseState(state.passports :+ completed, Map.empty))

private def parseLine(
    filename: String,
    line: String,
    lineNumber: Int,
    state: ParseState,
): Either[AocError, ParseState] = line.split("\\s+").toSeq
  .foldLeft[Either[AocError, Map[PassportField, String]]](Right(state.current)) {
    case (entries, token) => entries
        .flatMap(current => addEntry(current, filename, token, lineNumber))
  }.map(entries => state.copy(current = entries))
end parseLine

private def addEntry(
    current: Map[PassportField, String],
    filename: String,
    token: String,
    lineNumber: Int,
): Either[AocError, Map[PassportField, String]] = token.indexOf(':') match
  case -1 =>
    Left(AocError.ParseError(filename, s"line $lineNumber: expected key:value, got \"$token\""))
  case colon =>
    val key = token.substring(0, colon)
    val value = token.substring(colon + 1)
    if key.isEmpty then
      Left(AocError.ParseError(filename, s"line $lineNumber: empty field name in \"$token\""))
    else if value.isEmpty then
      Left(AocError.ParseError(filename, s"line $lineNumber: empty value for \"$key\""))
    else
      parseField(key) match
        case None =>
          Left(AocError.ParseError(filename, s"line $lineNumber: unknown field \"$key\""))
        case Some(field) =>
          if current.contains(field) then
            Left(
              AocError.ParseError(filename, s"line $lineNumber: duplicate field \"${field.label}\"")
            )
          else Right(current.updated(field, value))
end addEntry
