package aoc2022.day05

/** The crate on top of every stack after applying all moves one at a time. */
def part1(input: Input): Option[String] =
  val finalStacks = input.moves.foldLeft[Option[Vector[Seq[Crate]]]](Some(input.stacks)) {
    (current, move) => current.flatMap(stacks => applyMove(stacks, move, preserveOrder = false))
  }
  finalStacks.flatMap(topsOf)
