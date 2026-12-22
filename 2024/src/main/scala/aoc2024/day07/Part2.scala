package aoc2024.day07

import scala.annotation.tailrec

/** Whether some left-to-right placement of `+`, `*`, and `||` reaches an equation's test value. */
private def canMatchAll(equation: CalibrationEquation): Boolean = equation.operands match
  case first +: rest => reachesAll(equation.testValue, first, rest)
  case Seq()         => false

/** Search left-to-right placements; every operator grows a positive accumulator, so it can be
  * pruned.
  */
private def reachesAll(testValue: Long, accumulated: Long, remaining: Seq[Long]): Boolean =
  if accumulated > testValue then false
  else
    remaining match
      case Seq()        => accumulated == testValue
      case next +: rest =>
        val added = Option.when(next <= testValue - accumulated)(accumulated + next)
        val multiplied = Option.when(next <= testValue / accumulated)(accumulated * next)
        val concatenated = concatenate(accumulated, next, testValue)
        added.exists(result => reachesAll(testValue, result, rest)) ||
        multiplied.exists(result => reachesAll(testValue, result, rest)) ||
        concatenated.exists(result => reachesAll(testValue, result, rest))
end reachesAll

/** The decimal shift that glues `value`'s digits onto the right of a number, or `None` if it
  * overflows.
  */
@tailrec
private def digitShift(value: Long, factor: Long = 10L): Option[Long] =
  if value < factor then Some(factor)
  else if factor > Long.MaxValue / 10 then None
  else digitShift(value, factor * 10L)

/** `accumulated || next` when the concatenation stays within `limit`, else `None`. */
private def concatenate(accumulated: Long, next: Long, limit: Long): Option[Long] = digitShift(next)
  .flatMap { factor =>
    if factor > limit / accumulated then None
    else
      val shifted = accumulated * factor
      Option.when(shifted <= limit - next)(shifted + next)
  }
end concatenate

/** Sum the test values of the equations that `+`, `*`, and `||` can satisfy. */
def part2(equations: Seq[CalibrationEquation]): Long = equations
  .collect { case equation if canMatchAll(equation) => equation.testValue }.sum
