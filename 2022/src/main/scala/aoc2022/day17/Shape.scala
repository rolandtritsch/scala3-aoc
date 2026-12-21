package aoc2022.day17

/** The rock's cells relative to its left edge and bottom edge. */
def shapeCells(shape: RockShape): Seq[Cell] = shape match
  case RockShape.Horizontal => Seq(Cell(0, 0), Cell(1, 0), Cell(2, 0), Cell(3, 0))
  case RockShape.Plus       => Seq(Cell(1, 0), Cell(0, 1), Cell(1, 1), Cell(2, 1), Cell(1, 2))
  case RockShape.Corner     => Seq(Cell(0, 0), Cell(1, 0), Cell(2, 0), Cell(2, 1), Cell(2, 2))
  case RockShape.Vertical   => Seq(Cell(0, 0), Cell(0, 1), Cell(0, 2), Cell(0, 3))
  case RockShape.Square     => Seq(Cell(0, 0), Cell(1, 0), Cell(0, 1), Cell(1, 1))
end shapeCells
