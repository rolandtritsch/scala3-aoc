package aoc2023.day24

/** Number of pairs of hailstones whose future XY paths cross inside the test area. */
def part1(hailstones: Seq[Hailstone], area: TestArea): Long = hailstones.zipWithIndex
  .foldLeft(0L) { case (count, (first, index)) =>
    hailstones.drop(index + 1).foldLeft(count) { (total, second) =>
      if crossesInArea(first, second, area) then total + 1 else total
    }
  }
end part1

/** True when the two forward XY paths cross inside the inclusive test area. */
private def crossesInArea(first: Hailstone, second: Hailstone, area: TestArea): Boolean =
  val px1 = BigInt(first.position.x)
  val py1 = BigInt(first.position.y)
  val dx = BigInt(second.position.x) - px1
  val dy = BigInt(second.position.y) - py1
  val vx1 = BigInt(first.velocity.x)
  val vy1 = BigInt(first.velocity.y)
  val vx2 = BigInt(second.velocity.x)
  val vy2 = BigInt(second.velocity.y)
  val det = vx1 * vy2 - vy1 * vx2
  if det == 0 then false
  else
    val sign = if det < 0 then BigInt(-1) else BigInt(1)
    val denominator = det * sign
    val firstTimeNumerator = (dx * vy2 - dy * vx2) * sign
    val secondTimeNumerator = (dx * vy1 - dy * vx1) * sign
    if firstTimeNumerator < 0 || secondTimeNumerator < 0 then false
    else
      val xNumerator = px1 * denominator + vx1 * firstTimeNumerator
      val yNumerator = py1 * denominator + vy1 * firstTimeNumerator
      val minBound = BigInt(area.min) * denominator
      val maxBound = BigInt(area.max) * denominator
      minBound <= xNumerator && xNumerator <= maxBound && minBound <= yNumerator &&
      yNumerator <= maxBound
end crossesInArea
