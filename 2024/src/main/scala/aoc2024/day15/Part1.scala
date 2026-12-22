package aoc2024.day15

/** Sum the GPS coordinates of all boxes after the robot attempts every move. */
def part1(puzzle: WarehousePuzzle): Int =
  val finished = puzzle.moves.foldLeft(puzzle.warehouse)(moveRobot)
  finished.boxes.toSeq.map(gps).sum
