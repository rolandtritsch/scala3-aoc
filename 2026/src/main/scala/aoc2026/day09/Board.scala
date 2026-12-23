package aoc2026.day09

/** The rectangular mainboard grid, stored in Vectors for O(1) neighbour lookups. */
final case class Board(rows: Vector[Vector[Cell]])
