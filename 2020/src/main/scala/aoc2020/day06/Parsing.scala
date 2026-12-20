package aoc2020.day06

import aoc2020.util.AocError

/** Parse blank-line-separated groups of answer lines; each letter is one question. */
def parse(filename: String, input: String): Either[AocError, Input] =
  val lines = input.linesIterator.zipWithIndex.toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one customs group"))
  else
    lines.foldLeft[Either[AocError, ParseState]](Right(ParseState(Seq.empty, Seq.empty))) {
      case (state, (rawLine, index)) =>
        val lineNumber = index + 1
        val line = rawLine.trim
        for
          current <- state
          next <-
            if line.isEmpty then finishGroup(filename, lineNumber, current)
            else
              for person <- parsePerson(filename, line, lineNumber)
              yield current.copy(current = current.current :+ person)
        yield next
    }.flatMap(state => finishGroup(filename, lines.length, state)).flatMap { finished =>
      if finished.completed.isEmpty then
        Left(AocError.ParseError(filename, "expected at least one customs group"))
      else Right(Input(finished.completed))
    }
end parse

private def finishGroup(
    filename: String,
    lineNumber: Int,
    state: ParseState,
): Either[AocError, ParseState] =
  if state.current.isEmpty then
    Left(AocError.ParseError(
      filename,
      s"line $lineNumber: expected an answer line, blank line has no group to close",
    ))
  else Right(ParseState(state.completed :+ Group(state.current), Seq.empty))
end finishGroup

private def parsePerson(
    filename: String,
    line: String,
    lineNumber: Int,
): Either[AocError, PersonAnswers] = line.zipWithIndex
  .foldLeft[Either[AocError, Set[Question]]](Right(Set.empty)) { case (result, (symbol, index)) =>
    val column = index + 1
    for
      questions <- result
      question <- questionFromChar(symbol).toRight(AocError.ParseError(
        filename,
        s"line $lineNumber, column $column: unexpected answer character '$symbol'",
      ))
      _ <-
        if questions.contains(question) then
          Left(AocError.ParseError(
            filename,
            s"line $lineNumber, column $column: duplicate answer character '$symbol'",
          ))
        else Right(())
    yield questions + question
  }.map(questions => PersonAnswers(questions))
end parsePerson
