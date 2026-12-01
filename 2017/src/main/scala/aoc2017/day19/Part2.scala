package aoc2017.day19

import scala.annotation.tailrec

/** The number of steps the packet takes while following the routing diagram, counting the entry
  * cell and the terminal cell.
  */
def part2(input: Input): Int = countSteps(input, Position(0, entryColumn(input)), Direction.Down, 0)

@tailrec
def countSteps(input: Input, pos: Position, dir: Direction, steps: Int): Int = input
  .cellAt(pos) match
  case Some(Cell.Letter(_)) => countSteps(input, pos.step(dir), dir, steps + 1)
  case Some(Cell.Turn)      =>
    val next = turn(input, pos, dir)
    countSteps(input, pos.step(next), next, steps + 1)
  case Some(Cell.Vertical | Cell.Horizontal) => countSteps(input, pos.step(dir), dir, steps + 1)
  case _                                     => steps
end countSteps
