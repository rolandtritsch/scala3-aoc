package aoc2019.day11

import scala.annotation.tailrec

/** Direction the robot is facing. */
private enum Direction:
  case Up, Right, Down, Left

/** Turn the robot based on the output value: 0 = left 90 degrees, 1 = right 90 degrees. */
private def turn(current: Direction, turnCode: Long): Direction = (current, turnCode) match
  case (Direction.Up,    0L) => Direction.Left
  case (Direction.Up,    1L) => Direction.Right
  case (Direction.Right, 0L) => Direction.Up
  case (Direction.Right, 1L) => Direction.Down
  case (Direction.Down,  0L) => Direction.Right
  case (Direction.Down,  1L) => Direction.Left
  case (Direction.Left,  0L) => Direction.Down
  case (Direction.Left,  1L) => Direction.Up
  case _                      => current // keep facing same direction for unexpected codes

/** Move one panel forward in the facing direction. */
private def move(pos: (Int, Int), dir: Direction): (Int, Int) =
  val (x, y) = pos
  dir match
    case Direction.Up    => (x, y - 1)
    case Direction.Down  => (x, y + 1)
    case Direction.Left  => (x - 1, y)
    case Direction.Right => (x + 1, y)

/** Run the painting robot and return the set of panels that were painted at least once. */
def runRobot(program: Memory): Set[(Int, Int)] =
  @tailrec
  def loop(
      state: VMState,
      pos: (Int, Int),
      dir: Direction,
      painted: Map[(Int, Int), Long],
      awaitingSecondOutput: Boolean,
      paintColor: Long,
  ): Set[(Int, Int)] =
    if state.halted then painted.keySet
    else
      if !awaitingSecondOutput then
        // Provide current panel color as input (0 = black, 1 = white)
        val panelColor = painted.getOrElse(pos, 0L)
        val (newState, maybeOutput) = resume(state, Seq(panelColor))
        maybeOutput match
          case None =>
            // Program halted or needs more input (shouldn't happen here)
            painted.keySet
          case Some(color) =>
            // First output: paint the panel
            val newPainted = painted.updated(pos, color)
            // Continue to get the direction output
            loop(newState, pos, dir, newPainted, true, color)
      else
        // Get the second output: direction to turn
        val (newState, maybeOutput) = resume(state, Seq.empty)
        maybeOutput match
          case None =>
            // Program halted after painting but before turning
            painted.keySet
          case Some(turnCode) =>
            val newDir = turn(dir, turnCode)
            val newPos = move(pos, newDir)
            loop(newState, newPos, newDir, painted, false, 0L)

  loop(VMState.initial(program), (0, 0), Direction.Up, Map.empty, false, 0L)
end runRobot

/** Count how many panels the robot paints at least once. */
def part1(input: Input): Int =
  runRobot(input.program).size
