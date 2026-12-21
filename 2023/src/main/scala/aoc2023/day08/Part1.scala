package aoc2023.day08

import scala.annotation.tailrec

/** Steps needed to reach ZZZ from AAA while cycling the instructions.
  *
  * Returns None when the instructions are empty or the walk would repeat a (node, instruction
  * index) state without reaching ZZZ.
  */
def part1(wasteland: Wasteland): Option[Int] =
  if wasteland.instructions.isEmpty then None else walk(wasteland, startNode, 0, 0, Set.empty)

/** Walk one step at a time, detecting any state that would repeat forever. */
@tailrec
private def walk(
    wasteland: Wasteland,
    node: Node,
    instructionIndex: Int,
    steps: Int,
    seen: Set[(Node, Int)],
): Option[Int] =
  if node == goalNode then Some(steps)
  else if seen.contains((node, instructionIndex)) then None
  else
    // The index stays in bounds because it is reduced modulo the non-empty
    // instruction count.
    val direction = wasteland.instructions(instructionIndex)
    step(wasteland, node, direction) match
      case Some(next) =>
        val nextIndex = (instructionIndex + 1) % wasteland.instructions.length
        walk(wasteland, next, nextIndex, steps + 1, seen + ((node, instructionIndex)))
      case None => None
end walk
