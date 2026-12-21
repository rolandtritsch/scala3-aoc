package aoc2023.day22

/** Number of bricks that can be safely disintegrated once the stack has settled. */
def part1(bricks: Seq[Brick]): Int =
  val stack = buildStack(settle(bricks))
  val blocked = stack.bricks.indices.flatMap { brickIndex =>
    val supporting = supporters(stack, brickIndex)
    if supporting.size == 1 then supporting else Set.empty[Int]
  }.toSet
  stack.bricks.length - blocked.size
end part1
