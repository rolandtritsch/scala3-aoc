package aoc2023.day23

enum Tile:
  case Wall
  case Path
  case Slope(direction: Direction)
end Tile
