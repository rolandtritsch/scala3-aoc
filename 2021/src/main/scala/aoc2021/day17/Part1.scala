package aoc2021.day17

import scala.annotation.tailrec

/** The highest y position a shot with vertical velocity `velocityY` reaches. */
private def peakHeight(velocityY: Int): Int =
  if velocityY > 0 then velocityY * (velocityY + 1) / 2 else 0

/** Slow the horizontal velocity by one toward zero. */
private def drag(velocityX: Int): Int =
  if velocityX > 0 then velocityX - 1 else if velocityX < 0 then velocityX + 1 else 0

/** Simulate a shot from the launch point until it enters the area or falls below it for good. */
private def reachesTarget(area: TargetArea, velocityX: Int, velocityY: Int): Boolean =
  // Once y drops below the area it only keeps falling, so the simulation can stop there.
  @tailrec
  def step(x: Int, y: Int, stepX: Int, stepY: Int): Boolean =
    val nextX = x + stepX
    val nextY = y + stepY
    if withinTarget(area, nextX, nextY) then true
    else if nextY < area.yMin then false
    else step(nextX, nextY, drag(stepX), stepY - 1)
  end step
  step(0, 0, velocityX, velocityY)
end reachesTarget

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
