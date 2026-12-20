package aoc2020.day03

/** A single map square. */
enum Terrain:
  case Open, Tree
end Terrain

private[day03] def parseTerrain(symbol: Char): Option[Terrain] = PartialFunction.condOpt(symbol):
  case '.' => Terrain.Open
  case '#' => Terrain.Tree
