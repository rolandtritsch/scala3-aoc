package aoc2026.day07

import scala.annotation.tailrec

/** Every location whose coordinates can be derived from the instructions.
  *
  * Each pass applies every instruction that has enough known locations to fix another one; passes
  * repeat until no more locations become known. Instructions in components with no absolute
  * position never become known and are ignored.
  */
def resolve(instructions: Seq[Instruction]): Map[LocationName, Position] =
  @tailrec
  def loop(known: Map[LocationName, Position]): Map[LocationName, Position] =
    val next = instructions.foldLeft(known)(applyInstruction)
    if next.size == known.size then next else loop(next)

  loop(instructions.foldLeft(Map.empty)(applyInstruction))
end resolve

/** Apply one instruction to the known positions, adding a position only when it is determined. */
private def applyInstruction(
    known: Map[LocationName, Position],
    instruction: Instruction,
): Map[LocationName, Position] = instruction match
  case Instruction.At(location, position) =>
    if known.contains(location) then known else known.updated(location, position)
  case Instruction.OffsetFrom(location, offset, origin) =>
    (known.get(location), known.get(origin)) match
      case (None, Some(position)) => known.updated(location, offsetPosition(position, offset))
      case (Some(position), None) => known.updated(origin, unoffsetPosition(position, offset))
      case _                      => known
  case Instruction.Between(location, first, second) =>
    (known.get(location), known.get(first), known.get(second)) match
      case (None, Some(a), Some(b)) => midpoint(a, b)
          .fold(known)(position => known.updated(location, position))
      case (Some(position), Some(a), None) => known.updated(second, oppositeEndpoint(position, a))
      case (Some(position), None, Some(b)) => known.updated(first, oppositeEndpoint(position, b))
      case _                               => known
end applyInstruction
