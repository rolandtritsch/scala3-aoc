package aoc2021.day10

/** One opening or closing navigation character. */
enum Symbol:
  case Open(bracket: Bracket)
  case Close(bracket: Bracket)
end Symbol

/** Parse a raw navigation character into its domain symbol. */
private[day10] def parseSymbol(character: Char): Option[Symbol] = PartialFunction
  .condOpt(character):
    case '(' => Symbol.Open(Bracket.Round)
    case ')' => Symbol.Close(Bracket.Round)
    case '[' => Symbol.Open(Bracket.Square)
    case ']' => Symbol.Close(Bracket.Square)
    case '{' => Symbol.Open(Bracket.Curly)
    case '}' => Symbol.Close(Bracket.Curly)
    case '<' => Symbol.Open(Bracket.Angle)
    case '>' => Symbol.Close(Bracket.Angle)
end parseSymbol
