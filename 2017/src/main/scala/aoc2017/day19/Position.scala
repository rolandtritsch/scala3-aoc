package aoc2017.day19

final case class Position(row: Int, col: Int):
  def step(dir: Direction): Position = Position(row + dir.dRow, col + dir.dCol)
