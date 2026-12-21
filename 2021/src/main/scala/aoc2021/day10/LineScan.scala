package aoc2021.day10

import scala.annotation.tailrec

/** Outcome of scanning one navigation line left to right. */
enum LineScan:
  case Corrupted(bracket: Bracket)
  case Incomplete(opens: Seq[Bracket])
end LineScan

/** Scan one line, returning the first illegal close or the unclosed open brackets (top first). */
def scanLine(symbols: Seq[Symbol]): LineScan =
  @tailrec
  def scan(remaining: List[Symbol], open: List[Bracket]): LineScan = remaining match
    case Nil                           => LineScan.Incomplete(open)
    case Symbol.Open(bracket) :: rest  => scan(rest, bracket :: open)
    case Symbol.Close(bracket) :: rest => open match
        case top :: others if top == bracket => scan(rest, others)
        case _                               => LineScan.Corrupted(bracket)
  end scan

  scan(symbols.toList, Nil)
end scanLine
