package aoc2018.day10

import scala.annotation.tailrec

/** The position of `star` after `t` seconds. */
def positionAt(star: Star, t: Int): Coord =
  Coord(star.position.x + star.velocity.x * t, star.position.y + star.velocity.y * t)

/** The time (in seconds) at which the stars are most tightly aligned vertically.
  *
  * The vertical span `max(y + vy*t) - min(y + vy*t)` is convex in `t`: it shrinks to a single
  * minimum and then grows again. Walking one second at a time and stopping at the first increase
  * lands on that minimum.
  */
def alignmentTime(stars: Seq[Star]): Int =
  @tailrec
  def loop(t: Int, previousHeight: Int): Int =
    val height = verticalSpan(stars, t)
    if height > previousHeight then t - 1 else loop(t + 1, height)
  loop(1, verticalSpan(stars, 0))
end alignmentTime

private def verticalSpan(stars: Seq[Star], t: Int): Int =
  val ys = stars.map(star => star.position.y + star.velocity.y * t)
  ys.max - ys.min
