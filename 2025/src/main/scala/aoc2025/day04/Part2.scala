package aoc2025.day04

/** Count every roll removable by repeatedly clearing currently accessible rolls. */
def part2(diagram: Diagram): Long =
  @scala.annotation.tailrec
  def loop(remaining: Set[Position], removed: Long): Long =
    val reachable = accessibleRolls(Diagram(remaining))
    if reachable.isEmpty then removed else loop(remaining -- reachable, removed + reachable.size)
  loop(diagram.rolls, 0L)

end part2
