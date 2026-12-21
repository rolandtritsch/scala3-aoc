package aoc2021.day10

import scala.annotation.tailrec

/** The syntax error score for each illegal closing character. */
private def illegalCloseScore(bracket: Bracket): Int = bracket match
  case Bracket.Round  => 3
  case Bracket.Square => 57
  case Bracket.Curly  => 1197
  case Bracket.Angle  => 25137

/** Find the first illegal closing symbol in one line, if the line is corrupted. */
private def firstIllegalClose(symbols: Seq[Symbol]): Option[Symbol.Close] =
  @tailrec
  def scan(remaining: List[Symbol], open: List[Bracket]): Option[Symbol.Close] = remaining match
    case Nil                           => None
    case Symbol.Open(bracket) :: rest  => scan(rest, bracket :: open)
    case Symbol.Close(bracket) :: rest => open match
        case top :: others if top == bracket => scan(rest, others)
        case _                               => Some(Symbol.Close(bracket))
  end scan

  scan(symbols.toList, Nil)
end firstIllegalClose

/** Sum the syntax error scores of the first illegal character on each corrupted line. */
def part1(input: Input): Int = input.lines.flatMap(line => firstIllegalClose(line.symbols))
  .map(symbol => illegalCloseScore(symbol.bracket)).sum
