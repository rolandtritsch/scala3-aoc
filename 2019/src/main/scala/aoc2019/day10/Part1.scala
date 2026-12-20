package aoc2019.day10

import scala.annotation.tailrec

/** Find the maximum number of asteroids detectable from any single asteroid. */
def part1(map: AsteroidMap): Int = map.asteroids.map(source => countVisible(source, map.asteroids))
  .max

/** Count how many other asteroids are visible from `source`. */
private def countVisible(source: Position, asteroids: Seq[Position]): Int = asteroids
  .filter(_ != source).distinctBy(target => reduce(target.x - source.x, target.y - source.y)).size

/** Reduce a direction vector (dx, dy) to lowest terms by dividing by gcd. */
private def reduce(dx: Int, dy: Int): (Int, Int) =
  val divisor = gcd(dx.abs, dy.abs)
  (dx / divisor, dy / divisor)

/** Greatest common divisor of two non-negative integers. */
@tailrec
private def gcd(a: Int, b: Int): Int = if b == 0 then a else gcd(b, a % b)
