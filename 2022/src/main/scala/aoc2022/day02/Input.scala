package aoc2022.day02

import aoc2022.util.AocError

/** The validated list of rounds, one per input line. */
final case class Input(rounds: Seq[Round])
end Input

/** Parse one "opponent response" round per line. */
def parse(filename: String, input: String): Either[AocError, Input] =
  val lines = input.linesIterator.toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one round"))
  else
    lines.zipWithIndex.foldLeft[Either[AocError, Seq[Round]]](Right(Seq.empty)) {
      case (result, (line, index)) =>
        for
          rounds <- result
          round <- parseRound(filename, line.trim, index + 1)
        yield rounds :+ round
    }.map(Input(_))
end parse

private def parseRound(filename: String, line: String, lineNumber: Int): Either[AocError, Round] =
  line.split("\\s+").toSeq match
    case Seq(opponentToken, responseToken) =>
      for
        opponent <- parseOpponent(filename, lineNumber, opponentToken)
        strategy <- parseStrategy(filename, lineNumber, responseToken)
      yield Round(opponent, strategy)
    case _ =>
      Left(AocError.ParseError(filename, s"line $lineNumber: expected two symbols: '$line'"))
end parseRound
