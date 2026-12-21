package aoc2021.day10

/** The syntax error score for each illegal closing character. */
private def illegalCloseScore(bracket: Bracket): Int = bracket match
  case Bracket.Round  => 3
  case Bracket.Square => 57
  case Bracket.Curly  => 1197
  case Bracket.Angle  => 25137

/** Find the first illegal closing bracket in one line, if the line is corrupted. */
private def firstIllegalClose(symbols: Seq[Symbol]): Option[Bracket] = scanLine(symbols) match
  case LineScan.Corrupted(bracket) => Some(bracket)
  case LineScan.Incomplete(_)      => None

/** Sum the syntax error scores of the first illegal character on each corrupted line. */
def part1(input: Input): Int = input.lines.flatMap(line => firstIllegalClose(line.symbols))
  .map(illegalCloseScore).sum
