package aoc2022.day17

import aoc2022.util.AocError

/** The validated jet pattern, one direction per symbol. */
final case class Input(jets: Seq[Jet])
end Input

/** Parse the single jet-pattern line into validated directions. */
def parse(filename: String, input: String): Either[AocError, Input] =
  val pattern = input.trim
  if pattern.isEmpty then Left(AocError.ParseError(filename, "expected a non-empty jet pattern"))
  else
    pattern.zipWithIndex.foldLeft[Either[AocError, Seq[Jet]]](Right(Seq.empty)):
      case (result, (symbol, index)) =>
        for
          jets <- result
          jet <- parseJet(filename, symbol, index)
        yield jets :+ jet
    .map(Input(_))
end parse

private def parseJet(filename: String, symbol: Char, index: Int): Either[AocError, Jet] =
  symbol match
    case '<'   => Right(Jet.PushLeft)
    case '>'   => Right(Jet.PushRight)
    case other =>
      Left(AocError.ParseError(filename, s"character ${index + 1}: invalid jet '$other'"))
end parseJet
