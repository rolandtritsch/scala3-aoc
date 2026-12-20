package aoc2019.day17

import scala.annotation.tailrec

/** Wake the vacuum robot (set program[0] = 2), parse the scaffold, compute a path that visits every
  * scaffold tile, compress it into movement routines, feed them as ASCII input, and return the dust
  * amount reported.
  */
def part2(input: Input): Long =
  val program = input.program.updated(0, 2L)
  val initial = VMState.initial(program)

  // Run until first input wait — outputs are the camera feed
  val (afterCamera, cameraOutputs) = collectUntilInput(initial)

  val grid = parseCameraOutput(cameraOutputs)
  val (startR, startC, startDir) = findRobot(grid)

  // Walk the scaffold to produce a path of moves
  val moves = walkPath(grid, startR, startC, startDir)

  // Compress moves into routines A, B, C + main
  val (mainRoutine, funcA, funcB, funcC) = compressPath(moves)

  // Convert routines to ASCII input bytes
  val inputBytes: Seq[Long] = asciiLine(mainRoutine) ++ asciiLine(funcA) ++ asciiLine(funcB) ++
    asciiLine(funcC) ++ asciiLine("n")

  // Feed the routines and collect the dust output
  val (finalState, dustOutputs) = runWithInput(afterCamera, inputBytes)
  dustOutputs.last
end part2

/** Collect all outputs from the VM until it halts or needs input. Uses an accumulator for tail
  * recursion.
  */
@tailrec
private def collectUntilInput(state: VMState, acc: Seq[Long] = Seq.empty): (VMState, Seq[Long]) =
  val (newState, maybeOutput) = resume(state, Seq.empty)
  maybeOutput match
    case Some(value) => collectUntilInput(newState, acc :+ value)
    case None        => (newState, acc)

/** Feed inputs to the VM, collecting all outputs. */
private def runWithInput(state: VMState, inputs: Seq[Long]): (VMState, Seq[Long]) =
  if state.halted then (state, Seq.empty)
  else if inputs.isEmpty then
    // No more inputs — collect remaining outputs
    collectUntilInput(state)
  else
    val (afterInput, maybeOutput) = resume(state, Seq(inputs.head))
    val (afterCollect, outputs) = collectUntilInput(afterInput)
    val (afterRest, rest) = runWithInput(afterCollect, inputs.tail)
    val allOut = maybeOutput.toSeq ++ outputs ++ rest
    (afterRest, allOut)
end runWithInput

/** Convert an ASCII string plus newline to a sequence of Long ASCII codes. */
private def asciiLine(s: String): Seq[Long] = s.map(_.toLong) :+ 10L

/** Find the robot's position and direction in the grid. */
private def findRobot(grid: Array[Array[Char]]): (Int, Int, Char) =
  val results =
    for
      r <- grid.indices
      c <- grid(r).indices
      ch = grid(r)(c) if ch == '^' || ch == 'v' || ch == '<' || ch == '>'
    yield (r, c, ch)
  results.head
end findRobot

private val DirectionOffsets: Map[Char, (Int, Int)] =
  Map('^' -> (-1, 0), 'v' -> (1, 0), '<' -> (0, -1), '>' -> (0, 1))

private val LeftTurn: Map[Char, Char] = Map('^' -> '<', '<' -> 'v', 'v' -> '>', '>' -> '^')

private val RightTurn: Map[Char, Char] = Map('^' -> '>', '>' -> 'v', 'v' -> '<', '<' -> '^')

private def inBounds(grid: Array[Array[Char]], r: Int, c: Int): Boolean = r >= 0 &&
  r < grid.length && c >= 0 && c < grid(r).length

private def isScaffold(grid: Array[Array[Char]], r: Int, c: Int): Boolean = inBounds(grid, r, c) &&
  grid(r)(c) == '#'

/** Walk the scaffold path starting from the robot, recording turns and forward distances. Returns a
  * sequence of move tokens (e.g. "L", "R", "10", "8").
  */
private def walkPath(
    grid: Array[Array[Char]],
    startR: Int,
    startC: Int,
    startDir: Char,
): Seq[String] =
  @tailrec
  def loop(
      r: Int,
      c: Int,
      dir: Char,
      forwardCount: Int,
      moves: Seq[String],
      visited: Set[(Int, Int)],
  ): Seq[String] =
    val (dr, dc) = DirectionOffsets(dir)
    val nr = r + dr
    val nc = c + dc

    if isScaffold(grid, nr, nc) then
      // Can move forward
      loop(nr, nc, dir, forwardCount + 1, moves, visited + ((r, c)))
    else
      // Can't move forward — record forward count if any
      val movesWithForward = if forwardCount > 0 then moves :+ forwardCount.toString else moves

      // Mark current as visited
      val visitedWithCurrent = visited + ((r, c))

      // Check left and right for turns
      val leftDir = LeftTurn(dir)
      val rightDir = RightTurn(dir)
      val (ldr, ldc) = DirectionOffsets(leftDir)
      val (rdr, rdc) = DirectionOffsets(rightDir)
      val leftR = r + ldr
      val leftC = c + ldc
      val rightR = r + rdr
      val rightC = c + rdc

      val leftScaffold = isScaffold(grid, leftR, leftC) &&
        !visitedWithCurrent.contains((leftR, leftC))
      val rightScaffold = isScaffold(grid, rightR, rightC) &&
        !visitedWithCurrent.contains((rightR, rightC))

      if leftScaffold && rightScaffold then
        // Both sides available — choose the one that hasn't been visited
        loop(r, c, leftDir, 0, movesWithForward :+ "L", visitedWithCurrent)
      else if leftScaffold then loop(r, c, leftDir, 0, movesWithForward :+ "L", visitedWithCurrent)
      else if rightScaffold then
        loop(r, c, rightDir, 0, movesWithForward :+ "R", visitedWithCurrent)
      else
        // Dead end — done
        movesWithForward
  end loop

  loop(startR, startC, startDir, 0, Seq.empty, Set.empty)
end walkPath

/** Describes a candidate function body for path compression: the token range and its string form.
  */
private final case class FuncDef(tokenRange: (Int, Int), str: String):
  def tokenCount: Int = tokenRange._2 - tokenRange._1 + 1

  def matches(tokens: IndexedSeq[String], start: Int): Boolean =
    val end = start + tokenCount
    end <= tokens.length &&
    tokens.slice(start, end) == tokens.slice(tokenRange._1, tokenRange._2 + 1)

end FuncDef

/** Compress a sequence of move tokens into main routine + functions A, B, C.
  *
  * Each function body and the main routine must be ≤ 20 characters (comma-separated, no newline).
  * The main routine calls A, B, or C, comma-separated.
  */
private def compressPath(moves: Seq[String]): (String, String, String, String) =
  val pathStr = moves.mkString(",")
  val tokens = moves.toIndexedSeq

  // Build candidate function bodies (contiguous token subsequences ≤ 20 chars)
  val candidates =
    for
      i <- tokens.indices
      j <- i until tokens.size
      str = tokens.slice(i, j + 1).mkString(",") if str.length <= 20
    yield FuncDef((i, j), str)

  // Try all combinations of A, B, C from candidates; pick the first that works
  val result =
    for
      a <- candidates
      b <- candidates if b.str != a.str
      c <- candidates if c.str != a.str && c.str != b.str
      main <- buildMain(tokens, a, b, c).toSeq
    yield (main, a.str, b.str, c.str)

  result.head
end compressPath

/** Try to build a main routine that decomposes tokens into calls to A, B, C. Returns None if no
  * valid decomposition exists.
  */
private def buildMain(
    tokens: IndexedSeq[String],
    a: FuncDef,
    b: FuncDef,
    c: FuncDef,
): Option[String] =
  def loop(pos: Int, calls: Seq[String]): Option[String] =
    if pos >= tokens.size then
      val mainStr = calls.mkString(",")
      if mainStr.length <= 20 then Some(mainStr) else None
    else
      val callsWithA =
        if a.matches(tokens, pos) then loop(pos + a.tokenCount, calls :+ "A") else None
      callsWithA.orElse:
        val callsWithB =
          if b.matches(tokens, pos) then loop(pos + b.tokenCount, calls :+ "B") else None
        callsWithB.orElse:
          val callsWithC =
            if c.matches(tokens, pos) then loop(pos + c.tokenCount, calls :+ "C") else None
          callsWithC
  end loop
  loop(0, Seq.empty)
end buildMain
