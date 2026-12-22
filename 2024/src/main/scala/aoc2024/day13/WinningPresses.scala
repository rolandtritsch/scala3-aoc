package aoc2024.day13

import scala.annotation.tailrec

/** The cheapest press counts that land the claw on `prize`, each at most `maxPresses`.
  *
  * Returns `None` when no press counts reach the prize. Buttons that span the plane admit at most
  * one solution; parallel buttons admit a whole family, so this also picks the cheapest member.
  */
def winningPresses(
    machine: ClawMachine,
    prize: Position,
    maxPresses: Option[Long],
): Option[Presses] =
  val ax = machine.buttonA.dx
  val ay = machine.buttonA.dy
  val bx = machine.buttonB.dx
  val by = machine.buttonB.dy
  val determinant = ax * by - ay * bx
  if determinant != 0 then uniquePresses(machine, prize, determinant, maxPresses)
  else parallelPresses(machine, prize, maxPresses)
end winningPresses

/** Solve independent button vectors with Cramer's rule; only exact non-negative counts count. */
private def uniquePresses(
    machine: ClawMachine,
    prize: Position,
    determinant: Long,
    maxPresses: Option[Long],
): Option[Presses] =
  val ax = machine.buttonA.dx
  val ay = machine.buttonA.dy
  val bx = machine.buttonB.dx
  val by = machine.buttonB.dy
  divideExact(prize.x * by - prize.y * bx, determinant)
    .zip(divideExact(ax * prize.y - ay * prize.x, determinant)).map((a, b) => Presses(a, b))
    .filter(presses => accepted(presses, maxPresses))
end uniquePresses

/** Solve parallel button vectors, whose reachable prizes form a line rather than the plane. */
private def parallelPresses(
    machine: ClawMachine,
    prize: Position,
    maxPresses: Option[Long],
): Option[Presses] =
  val ax = machine.buttonA.dx
  val ay = machine.buttonA.dy
  if ax == 0 && ay == 0 then stillButtonPresses(machine.buttonB, prize, maxPresses)
  else if prize.x * ay != prize.y * ax then None
  else if ax != 0 then minCostPresses(ax, machine.buttonB.dx, prize.x, maxPresses)
  else minCostPresses(ay, machine.buttonB.dy, prize.y, maxPresses)
end parallelPresses

/** Solve a machine whose A button never moves the claw: pressing it would only waste tokens. */
private def stillButtonPresses(
    buttonB: Button,
    prize: Position,
    maxPresses: Option[Long],
): Option[Presses] =
  val count =
    if buttonB.dx != 0 then divideExact(prize.x, buttonB.dx)
    else if buttonB.dy != 0 then divideExact(prize.y, buttonB.dy)
    else Option.when(prize.x == 0 && prize.y == 0)(0L)
  count.map(b => Presses(0, b))
    .filter(presses => presses.b * buttonB.dx == prize.x && presses.b * buttonB.dy == prize.y)
    .filter(presses => accepted(presses, maxPresses))
end stillButtonPresses

/** Cheapest non-negative press counts solving `u * a + v * b = w`, each at most `maxPresses`. */
private def minCostPresses(u: Long, v: Long, w: Long, maxPresses: Option[Long]): Option[Presses] =
  (u, v) match
    case (0, 0) => Option.when(w == 0)(Presses(0, 0))
        .filter(presses => accepted(presses, maxPresses))
    case (0, _) => divideExact(w, v).map(b => Presses(0, b))
        .filter(presses => accepted(presses, maxPresses))
    case (_, 0) => divideExact(w, u).map(a => Presses(a, 0))
        .filter(presses => accepted(presses, maxPresses))
    case _ => minCostGeneral(u, v, w, maxPresses)
end minCostPresses

/** Solve `u * a + v * b = w` for positive `u` and `v`, minimising the token cost of the presses. */
private def minCostGeneral(u: Long, v: Long, w: Long, maxPresses: Option[Long]): Option[Presses] =
  val common = greatestCommonDivisor(u, v)
  if w % common != 0 then None
  else
    val (_, x, y) = bezout(u, v)
    val scale = w / common
    val baseA = x * scale
    val baseB = y * scale
    // Every solution is `a = baseA + stepA * t` and `b = baseB - stepB * t` for some integer t.
    val stepA = v / common
    val stepB = u / common
    val lowest = maxPresses match
      case Some(limit) => math.max(ceilDivision(-baseA, stepA), ceilDivision(baseB - limit, stepB))
      case None        => ceilDivision(-baseA, stepA)
    val highest = maxPresses match
      case Some(limit) => math.min(floorDivision(baseB, stepB), floorDivision(limit - baseA, stepA))
      case None        => floorDivision(baseB, stepB)
    if lowest > highest then None
    else
      // Token cost changes linearly along t, so its cheapest value sits at an end of the range.
      val costSlope = CostPerA * stepA - CostPerB * stepB
      val chosen = if costSlope < 0 then highest else lowest
      Some(Presses(baseA + stepA * chosen, baseB - stepB * chosen))
end minCostGeneral

/** Whether press counts are non-negative and within the optional per-button limit. */
private def accepted(presses: Presses, maxPresses: Option[Long]): Boolean = presses.a >= 0 &&
  presses.b >= 0 && maxPresses.forall(limit => presses.a <= limit && presses.b <= limit)

/** `numerator / denominator` when the division is exact, otherwise `None`. */
private def divideExact(numerator: Long, denominator: Long): Option[Long] =
  require(denominator != 0, "exact division by zero")
  Option.when(numerator % denominator == 0)(numerator / denominator)

/** Floor division by a positive divisor. */
private def floorDivision(numerator: Long, divisor: Long): Long = Math.floorDiv(numerator, divisor)

/** Ceiling division by a positive divisor. */
private def ceilDivision(numerator: Long, divisor: Long): Long = -Math.floorDiv(-numerator, divisor)

/** Greatest common divisor of two positive integers. */
@tailrec
private def greatestCommonDivisor(a: Long, b: Long): Long =
  if b == 0 then a else greatestCommonDivisor(b, a % b)

/** Bézout coefficients: `u * x + v * y == greatestCommonDivisor(u, v)`, plus that divisor. */
private def bezout(u: Long, v: Long): (Long, Long, Long) = bezoutStep(u, v, 1L, 0L, 0L, 1L)

/** One extended Euclid step, tracking each remainder as a combination of `u` and `v`. */
@tailrec
private def bezoutStep(
    current: Long,
    remainder: Long,
    currentX: Long,
    currentY: Long,
    nextX: Long,
    nextY: Long,
): (Long, Long, Long) =
  if remainder == 0 then (current, currentX, currentY)
  else
    val quotient = current / remainder
    bezoutStep(
      remainder,
      current % remainder,
      nextX,
      nextY,
      currentX - quotient * nextX,
      currentY - quotient * nextY,
    )
end bezoutStep
