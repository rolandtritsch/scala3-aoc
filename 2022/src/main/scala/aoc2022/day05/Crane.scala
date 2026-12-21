package aoc2022.day05

/** Apply one crane instruction to the stacks.
  *
  * When `preserveOrder` is false the crates are moved one at a time (CrateMover 9000), so the
  * lifted group arrives reversed; when true the whole group moves at once (CrateMover 9001),
  * keeping its order.
  */
def applyMove(
    stacks: Vector[Seq[Crate]],
    move: Move,
    preserveOrder: Boolean,
): Option[Vector[Seq[Crate]]] =
  if move.count > stacks(move.from - 1).length then None
  else if move.from == move.to then Some(stacks)
  else
    val source = stacks(move.from - 1)
    val moved = source.takeRight(move.count)
    val remaining = source.dropRight(move.count)
    val lifted = if preserveOrder then moved else moved.reverse
    val destination = stacks(move.to - 1) ++ lifted
    Some(stacks.updated(move.from - 1, remaining).updated(move.to - 1, destination))
end applyMove

/** The crate on top of every stack, read left to right. */
def topsOf(stacks: Vector[Seq[Crate]]): Option[String] = stacks
  .foldLeft[Option[Seq[Char]]](Some(Seq.empty)) { (chars, stack) =>
    for
      accumulated <- chars
      top <- stack.lastOption
    yield accumulated :+ crateChar(top)
  }.map(_.mkString)
end topsOf
