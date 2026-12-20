package aoc2020.day18

import aoc2020.util.AocError

/** Parse one expression per non-empty line into flat operator chains, one per parenthesis group. */
def parse(filename: String, input: String): Either[AocError, Input] =
  val lines = input.linesIterator.zipWithIndex.map { case (rawLine, index) =>
    (rawLine.trim, index + 1)
  }.filter { case (line, _) => line.nonEmpty }.toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one expression"))
  else
    lines.foldLeft[Either[AocError, Seq[Expression]]](Right(Seq.empty)) {
      case (result, (line, lineNumber)) =>
        for
          expressions <- result
          expression <- parseLine(filename, lineNumber, line)
        yield expressions :+ expression
    }.map(Input(_))
end parse

private def parseLine(
    filename: String,
    lineNumber: Int,
    line: String,
): Either[AocError, Expression] = tokenize(filename, lineNumber, line).flatMap { tokens =>
  parseGroup(filename, lineNumber, tokens, 0).flatMap { case (expression, next) =>
    tokens.lift(next) match
      case None        => Right(expression)
      case Some(token) => Left(unexpected(filename, lineNumber, next, token))
  }
}
end parseLine

/** Parse `operand (operator operand)*` from `index`, stopping before `)` or the end of the tokens.
  */
private def parseGroup(
    filename: String,
    lineNumber: Int,
    tokens: Seq[Token],
    index: Int,
): Either[AocError, (Expression, Int)] = parseOperand(filename, lineNumber, tokens, index)
  .flatMap { case (first, afterFirst) =>
    // Not tail-recursive: each `Either.fold` callback recurses after unwrapping the operand
    // result, and recursion depth is bounded by one line's operator count.
    def loop(
        position: Int,
        rest: Seq[(Operator, Expression)],
    ): Either[AocError, (Expression, Int)] = tokens.lift(position) match
      case None | Some(Token.Close) => Right((Expression.Operation(first, rest), position))
      case Some(Token.Add) => parseOperand(filename, lineNumber, tokens, position + 1).fold(
          error => Left(error),
          { case (operand, next) => loop(next, rest :+ (Operator.Add -> operand)) },
        )
      case Some(Token.Multiply) => parseOperand(filename, lineNumber, tokens, position + 1).fold(
          error => Left(error),
          { case (operand, next) => loop(next, rest :+ (Operator.Multiply -> operand)) },
        )
      case Some(other) => Left(unexpected(filename, lineNumber, position, other))
    end loop
    loop(afterFirst, Seq.empty)
  }
end parseGroup

/** Parse one operand: a number, or a parenthesised group whose closing `)` is consumed. */
private def parseOperand(
    filename: String,
    lineNumber: Int,
    tokens: Seq[Token],
    index: Int,
): Either[AocError, (Expression, Int)] = tokens.lift(index) match
  case Some(Token.Number(value)) => Right((Expression.Number(value), index + 1))
  case Some(Token.Open)          => parseGroup(filename, lineNumber, tokens, index + 1).flatMap {
      case (inner, next) => tokens.lift(next) match
          case Some(Token.Close) => Right((inner, next + 1))
          case Some(other)       => Left(unexpected(filename, lineNumber, next, other))
          case None              => Left(missingClose(filename, lineNumber))
    }
  case Some(other) => Left(unexpected(filename, lineNumber, index, other))
  case None        => Left(AocError.ParseError(filename, s"line $lineNumber: expected an operand"))
end parseOperand

private def unexpected(filename: String, lineNumber: Int, tokenIndex: Int, token: Token): AocError =
  AocError.ParseError(
    filename,
    s"line $lineNumber: token ${tokenIndex + 1}: unexpected ${describe(token)}",
  )

private def missingClose(filename: String, lineNumber: Int): AocError = AocError
  .ParseError(filename, s"line $lineNumber: missing ')'")

private def describe(token: Token): String = token match
  case Token.Number(value) => s"number $value"
  case Token.Add           => "'+'"
  case Token.Multiply      => "'*'"
  case Token.Open          => "'('"
  case Token.Close         => "')'"
end describe
