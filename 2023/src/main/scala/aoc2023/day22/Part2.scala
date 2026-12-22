package aoc2023.day22

/** Sum of the number of bricks that would fall for each single-brick disintegration. */
def part2(bricks: Seq[Brick]): Int =
  val stack = buildStack(settle(bricks))
  val supportersByBrick = stack.bricks.indices.map(i => i -> supporters(stack, i)).toMap
  val bottomUp = stack.bricks.indices.sortBy(i => stack.bricks(i).zMin)
  stack.bricks.indices.map { removed =>
    val falling = bottomUp.foldLeft(Set(removed)) { (acc, brickIndex) =>
      if brickIndex == removed then acc
      else
        val brickSupporters = supportersByBrick(brickIndex)
        if brickSupporters.nonEmpty && brickSupporters.subsetOf(acc) then acc + brickIndex else acc
    }
    falling.size - 1
  }.sum
end part2
