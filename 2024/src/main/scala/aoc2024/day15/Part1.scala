package aoc2024.day15

/** The GPS coordinate of a box at `position`: 100 times its row plus its column. */
private def gps(position: Position): Int = 100 * position.row + position.col

/** Sum the GPS coordinates of all boxes after the robot attempts every move. */
def part1(puzzle: WarehousePuzzle): Int =
  val finished = puzzle.moves.foldLeft(puzzle.warehouse)(moveRobot)
  finished.boxes.toSeq.map(gps).sum
