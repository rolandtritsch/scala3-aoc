package aoc2020.day01

import aoc2020.util.AocError

/** All expense-report entries read from the input. */
final case class Input(expenses: Seq[Expense])

/** Parse every trimmed line as a non-negative integer; at least one entry is required. */
def parse(filename: String, input: String): Either[AocError, Input] = input.linesIterator
  .zipWithIndex
  .foldLeft[Either[AocError, Seq[Expense]]](Right(Seq.empty)) { case (result, (rawLine, index)) =>
    val lineNumber = index + 1
    val line = rawLine.trim
    for
      expenses <- result
      entry <- parseExpense(filename, line, lineNumber)
    yield expenses :+ entry
  }.flatMap { expenses =>
    if expenses.isEmpty then Left(AocError.ParseError(filename, "expected at least one entry"))
    else Right(Input(expenses))
  }
end parse

private def parseExpense(
    filename: String,
    line: String,
    lineNumber: Int,
): Either[AocError, Expense] =
  if line.isEmpty then Left(AocError.ParseError(filename, s"line $lineNumber: empty line"))
  else if !line.forall(isAsciiDigit) then
    Left(
      AocError
        .ParseError(filename, s"line $lineNumber: expected a non-negative integer, got \"$line\"")
    )
  else
    line.toIntOption
      .toRight(AocError.ParseError(filename, s"line $lineNumber: entry is out of range: \"$line\""))
      .map(expense)
end parseExpense

private def isAsciiDigit(symbol: Char): Boolean = symbol >= '0' && symbol <= '9'
