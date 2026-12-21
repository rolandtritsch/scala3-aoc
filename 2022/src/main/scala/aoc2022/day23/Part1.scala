package aoc2022.day23

/** Empty ground tiles inside the Elves' bounding rectangle after ten rounds. */
def part1(elves: Seq[Position]): Option[Int] = emptyGround(simulate(elves, 10))
