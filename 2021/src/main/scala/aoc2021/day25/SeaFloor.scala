package aoc2021.day25

/** A rectangular seafloor whose right and bottom edges wrap around.
  *
  * `cells` is row-major, so a cell's index is `row * width + column`.
  */
final case class SeaFloor(width: Int, height: Int, cells: Vector[Cell])
end SeaFloor
