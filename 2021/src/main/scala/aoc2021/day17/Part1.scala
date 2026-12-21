package aoc2021.day17

/** The highest y position a shot with vertical velocity `velocityY` reaches. */
private def peakHeight(velocityY: Int): Int =
  if velocityY > 0 then velocityY * (velocityY + 1) / 2 else 0

/** Find the highest y position reached by any shot that still enters the target area.
  *
  * The first y below the launch point on the way down is `-(velocityY + 1)`, so a vertical velocity
  * above `-yMin` overshoots the area, and a shot's peak is `velocityY * (velocityY + 1) / 2`. The
  * horizontal velocity needs no more than `xMax` because x never decreases.
  */
def part1(area: TargetArea): Int =
  val highestVelocityY = -area.yMin
  (highestVelocityY to 0 by -1).find(velocityY =>
    (0 to area.xMax).exists(velocityX => reachesTarget(area, velocityX, velocityY))
  ).fold(0)(peakHeight)
