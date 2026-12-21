package aoc2021.day10

import aoc2021.util.AocError

/** Points added for a closing character in an autocomplete completion string. */
private def completionScore(bracket: Bracket): Int = bracket match
  case Bracket.Round  => 1
  case Bracket.Square => 2
  case Bracket.Curly  => 3
  case Bracket.Angle  => 4

/** Score the completion string for the unclosed brackets, top of stack first. */
private def scoreIncomplete(opens: Seq[Bracket]): BigInt = opens
  .foldLeft(BigInt(0))((score, bracket) => score * 5 + completionScore(bracket))

/** Middle autocomplete score across all incomplete lines, discarding corrupted lines. */
def part2(input: Input): Either[AocError, BigInt] =
  val scores = input.lines.flatMap: line =>
    scanLine(line.symbols) match
      case LineScan.Corrupted(_)      => None
      case LineScan.Incomplete(opens) => Some(scoreIncomplete(opens))
  if scores.isEmpty then
    Left(AocError.ValidationError("Day10 part2: expected at least one incomplete line"))
  else if scores.length % 2 == 0 then
    Left(AocError.ValidationError(
      s"Day10 part2: expected an odd number of incomplete lines, got ${scores.length}"
    ))
  else Right(scores.sorted.apply(scores.length / 2))
end part2
