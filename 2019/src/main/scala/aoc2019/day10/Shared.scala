package aoc2019.day10

import scala.annotation.tailrec

/** Reduce a direction vector (dx, dy) to lowest terms by dividing by gcd. */
private[day10] def reduce(dx: Int, dy: Int): (Int, Int) =
  val divisor = gcd(dx.abs, dy.abs)
  (dx / divisor, dy / divisor)

/** Count how many other asteroids are visible from `source`. */
private[day10] def countVisible(source: Position, asteroids: Seq[Position]): Int = asteroids
  .filter(_ != source).distinctBy(target => reduce(target.x - source.x, target.y - source.y)).size

/** Greatest common divisor of two non-negative integers. */
@tailrec
private[day10] def gcd(a: Int, b: Int): Int = if b == 0 then a else gcd(b, a % b)
