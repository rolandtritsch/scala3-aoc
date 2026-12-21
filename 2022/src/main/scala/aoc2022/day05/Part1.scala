package aoc2022.day05

/** The crate on top of every stack after applying all moves one at a time. */
def part1(input: Input): Option[String] =
  val finalStacks = input.moves.foldLeft[Option[Vector[Seq[Crate]]]](Some(input.stacks)) {
    (current, move) => current.flatMap(stacks => applyMove(stacks, move))
  }
  finalStacks.flatMap(topsOf)

private def applyMove(stacks: Vector[Seq[Crate]], move: Move): Option[Vector[Seq[Crate]]] =
  if move.count > stacks(move.from - 1).length then None
  else if move.from == move.to then Some(stacks)
  else
    val source = stacks(move.from - 1)
    val moved = source.takeRight(move.count)
    val remaining = source.dropRight(move.count)
    // Crates are moved one at a time, so the lifted group arrives in reverse order.
    val destination = stacks(move.to - 1) ++ moved.reverse
    Some(stacks.updated(move.from - 1, remaining).updated(move.to - 1, destination))
end applyMove

private def topsOf(stacks: Vector[Seq[Crate]]): Option[String] = stacks
  .foldLeft[Option[Seq[Char]]](Some(Seq.empty)) { (chars, stack) =>
    for
      accumulated <- chars
      top <- stack.lastOption
    yield accumulated :+ crateChar(top)
  }.map(_.mkString)
end topsOf
