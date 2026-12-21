package aoc2021.day17

/** Count the distinct initial velocities that eventually enter the target area.
  *
  * Horizontal velocity must stay between 0 and `xMax`; x never increases past the first step and
  * negative velocity only moves away from the forward trench. Vertical velocity must be at least
  * `yMin` because the first step already falls below the area otherwise, and at most `-yMin` for
  * the same overshoot reason part 1 uses.
  */
def part2(area: TargetArea): Int =
  val velocityRange =
    for
      velocityX <- (0 to area.xMax).iterator
      velocityY <- (area.yMin to -area.yMin).iterator if reachesTarget(area, velocityX, velocityY)
    yield (velocityX, velocityY)
  velocityRange.size
end part2
