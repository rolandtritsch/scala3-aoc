package aoc2022.day05

/** The crate on top of every stack after applying all moves as whole groups. */
def part2(input: Input): Option[String] =
  val finalStacks = input.moves.foldLeft[Option[Vector[Seq[Crate]]]](Some(input.stacks)) {
    (current, move) => current.flatMap(stacks => applyMove(stacks, move, preserveOrder = true))
  }
  finalStacks.flatMap(topsOf)
