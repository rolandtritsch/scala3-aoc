package aoc2020.day11

/** The fixed state of one grid position. */
enum SeatState:
  case Floor, Empty, Occupied
end SeatState

private[day11] def parseSeatState(symbol: Char): Option[SeatState] = PartialFunction
  .condOpt(symbol):
    case '.' => SeatState.Floor
    case 'L' => SeatState.Empty
    case '#' => SeatState.Occupied
