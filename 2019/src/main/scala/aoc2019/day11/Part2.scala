package aoc2019.day11

import scala.annotation.tailrec

/** Run the robot starting from a white starting panel and return the painted panels. */
def runRobotPart2(program: Memory): Map[(Int, Int), Long] =
  @tailrec
  def loop(
      state: VMState,
      pos: (Int, Int),
      dir: Direction,
      painted: Map[(Int, Int), Long],
      awaitingSecondOutput: Boolean,
      paintColor: Long,
  ): Map[(Int, Int), Long] =
    if state.halted then painted
    else
      if !awaitingSecondOutput then
        val panelColor = painted.getOrElse(pos, 0L)
        val (newState, maybeOutput) = resume(state, Seq(panelColor))
        maybeOutput match
          case None        => painted
          case Some(color) =>
            val newPainted = painted.updated(pos, color)
            loop(newState, pos, dir, newPainted, true, color)
      else
        val (newState, maybeOutput) = resume(state, Seq.empty)
        maybeOutput match
          case None             => painted
          case Some(turnCode)   =>
            val newDir = turn(dir, turnCode)
            val newPos = move(pos, newDir)
            loop(newState, newPos, newDir, painted, false, 0L)

  // Start on a white panel
  loop(VMState.initial(program), (0, 0), Direction.Up, Map((0, 0) -> 1L), false, 0L)
end runRobotPart2

/** Render the painted panels as a grid of '#' (white) and ' ' (black). */
def renderPainted(painted: Map[(Int, Int), Long]): String =
  if painted.isEmpty then "(empty)"
  else
    val minX = painted.keys.map(_._1).min
    val maxX = painted.keys.map(_._1).max
    val minY = painted.keys.map(_._2).min
    val maxY = painted.keys.map(_._2).max
    (minY to maxY)
      .map: y =>
        (minX to maxX)
          .map: x =>
            painted.getOrElse((x, y), 0L) match
              case 1L => '#'
              case _  => ' '
          .mkString
      .mkString("\n")
end renderPainted

/** Recognize a single 4x6 letter glyph as a 24-char string (6 rows of 4 chars). */
private def recognizeLetter(pattern: String): Char = pattern match
  case " ## #  ##  ######  ##  #" => 'A'
  case "### #  ##  #### #   #   " => 'P'
  case "#  ##  ##  ##  ##  # ## " => 'U'
  case " ## #  ##   # ###  # ###" => 'G'
  case "### #  ##  #### # # #  #" => 'R'
  case "#####   ### #   #   #   " => 'F'
  case "#  ##  ######  ##  ##  #" => 'H'
  case _                          => '?'

/** Recognize the 8 capital letters from the painted grid. */
def recognizeLetters(painted: Map[(Int, Int), Long]): String =
  val minX = painted.keys.map(_._1).min
  val maxX = painted.keys.map(_._1).max
  val minY = painted.keys.map(_._2).min
  val maxY = painted.keys.map(_._2).max

  val letterCount = 8
  val letterWidth = 4
  (0 until letterCount).map: l =>
    val startX = minX + 1 + l * (letterWidth + 1)
    val rows = (minY to maxY).map: y =>
      (startX until startX + letterWidth).map: x =>
        painted.getOrElse((x, y), 0L) match
          case 1L => '#'
          case _  => ' '
      .mkString
    recognizeLetter(rows.mkString)
  .mkString
end recognizeLetters

/** Compute the registration identifier painted by the robot. */
def part2(input: Input): String =
  val painted = runRobotPart2(input.program)
  recognizeLetters(painted)
