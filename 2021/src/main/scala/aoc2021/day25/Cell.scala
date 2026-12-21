package aoc2021.day25

/** One location of the seafloor map. */
enum Cell:
  case Empty, EastFacing, SouthFacing

private[day25] def parseCell(symbol: Char): Option[Cell] = PartialFunction.condOpt(symbol) {
  case '.' => Cell.Empty
  case '>' => Cell.EastFacing
  case 'v' => Cell.SouthFacing
}
