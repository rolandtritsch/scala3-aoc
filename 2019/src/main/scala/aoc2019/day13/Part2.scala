package aoc2019.day13

import scala.annotation.tailrec

/** Collect all output values from the Intcode program until it either halts or needs input. */
private def collectOutputsUntilInput(state: VMState): (VMState, Seq[Long]) =
  @tailrec
  def loop(s: VMState, outputs: Seq[Long]): (VMState, Seq[Long]) =
    val (newState, maybeOutput) = resume(s, Seq.empty)
    maybeOutput match
      case Some(value) => loop(newState, outputs :+ value)
      case None        => (newState, outputs) // halted or paused for input
  loop(state, Seq.empty)
end collectOutputsUntilInput

/** Parse a flat sequence of Intcode outputs in groups of three, updating game state.
  *
  * Output triples are (x, y, tileId). When x == -1 && y == 0 the third value is a score update.
  * Tile id 3 is the paddle, tile id 4 is the ball.
  */
private def processOutputs(
    outputs: Seq[Long],
    score: Long,
    ballX: Long,
    paddleX: Long,
): (Long, Long, Long) =
  outputs.grouped(3).foldLeft((score, ballX, paddleX)):
    case ((sc, bx, px), Seq(x, y, tileId)) =>
      if x == -1L && y == 0L then (tileId, bx, px) // score display
      else tileId match
        case 3L => (sc, bx, x) // paddle
        case 4L => (sc, x, px) // ball
        case _  => (sc, bx, px)
    case (acc, _) => acc
end processOutputs

/** Determine joystick position: -1 (left), 0 (neutral), or 1 (right) to move paddle toward ball. */
private def joystick(ballX: Long, paddleX: Long): Long =
  if ballX < paddleX then -1L
  else if ballX > paddleX then 1L
  else 0L

/** Play the Breakout game: insert two quarters, then feed joystick inputs to track the ball.
  * Returns the score displayed after the last block is broken.
  */
@tailrec
private def play(state: VMState, score: Long, ballX: Long, paddleX: Long): Long =
  if state.halted then score
  else
    // Collect all outputs until the program needs input (or halts)
    val (newState, outputs) = collectOutputsUntilInput(state)
    val (s, bx, px) = processOutputs(outputs, score, ballX, paddleX)

    if newState.halted then s
    else
      val joy = joystick(bx, px)
      // Feed the joystick input; resume executes the input instruction and then
      // continues until the next output, halt, or another input wait.
      // It returns at most one output — collect it.
      val (afterInput, maybeFirstOutput) = resume(newState, Seq(joy))
      val firstBatch = maybeFirstOutput.toSeq

      // Collect any remaining outputs from this frame (the bulk of the tile updates)
      val (afterFrame, moreOutputs) = collectOutputsUntilInput(afterInput)

      val allOutputs = firstBatch ++ moreOutputs
      val (s2, bx2, px2) = processOutputs(allOutputs, s, bx, px)
      play(afterFrame, s2, bx2, px2)
end play

/** Solve Part 2: set memory[0] = 2 (insert quarters) and play the game. */
def part2(input: Input): String =
  val program = input.program.updated(0, 2L)
  play(VMState.initial(program), 0L, 0L, 0L).toString
