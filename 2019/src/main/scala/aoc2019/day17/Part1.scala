package aoc2019.day17

/** Run the ASCII camera program and find all scaffold intersections. For each intersection, the
  * alignment parameter is (col * row) where (row, col) is 1-indexed position. Return the sum of all
  * alignment parameters.
  */
def part1(input: Input): Int =
  val (_, outputs) = runToCompletion(VMState.initial(input.program), Seq.empty)
  val grid = parseCameraOutput(outputs)
  findIntersections(grid).map: (r, c) =>
    r * c
  .sum
end part1

/** Convert ASCII codes from the camera into a grid of characters. */
private def parseCameraOutput(outputs: Seq[Long]): Array[Array[Char]] =
  val (rows, lastRow) = outputs.foldLeft((Vector.empty[Array[Char]], Vector.empty[Char])):
    case ((done, current), 10L) =>
      if current.isEmpty then (done, current) // skip consecutive newlines
      else (done :+ current.toArray, Vector.empty[Char])
    case ((done, current), code) => (done, current :+ code.toInt.toChar)
  (if lastRow.isEmpty then rows else rows :+ lastRow.toArray).toArray
end parseCameraOutput

/** Find all scaffold intersections — tiles that are '#', with '#' above, below, left, and right. */
private def findIntersections(grid: Array[Array[Char]]): Seq[(Int, Int)] =
  val rows = grid.length
  val cols = if rows == 0 then 0 else grid(0).length

  (for
    r <- 1 until rows - 1
    c <- 1 until cols - 1 if grid(r)(c) == '#'
    if grid(r - 1)(c) == '#'
    if grid(r + 1)(c) == '#'
    if grid(r)(c - 1) == '#'
    if grid(r)(c + 1) == '#'
  yield (r, c)).toIndexedSeq
end findIntersections
