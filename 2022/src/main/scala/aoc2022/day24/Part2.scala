package aoc2022.day24

/** Fewest minutes to cross to the exit, return to the entrance, then cross again. */
def part2(valley: Valley): Option[Int] =
  val masks = blizzardMasks(valley)
  for
    first <- shortestPath(valley, masks, valley.entrance, valley.exit, 0)
    second <- shortestPath(valley, masks, valley.exit, valley.entrance, first)
    third <- shortestPath(valley, masks, valley.entrance, valley.exit, second)
  yield third
end part2
