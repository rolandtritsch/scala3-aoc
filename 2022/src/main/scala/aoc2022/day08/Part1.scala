package aoc2022.day08

/** Count the trees visible from outside the grid along a row or column. */
def part1(forest: Forest): Int = forest.heights.toSeq.count { case (position, height) =>
  Direction.values.exists { direction =>
    heightsToward(forest, position, direction).forall(other => shorterThan(other, height))
  }
}
