package aoc2022.day15

/** The distress beacon's tuning frequency: x times 4000000 plus y. */
def tuningFrequency(position: Position): Long = position.x * 4000000L + position.y

/** Tuning frequency of the unique uncovered position in the full search square. */
def part2(input: Input): Option[Long] = distressBeacon(input, 4000000L).map(tuningFrequency)

/** Find the unique position in [0, bound]^2 that no sensor excludes.
  *
  * Under the rotation u = x + y and v = x - y, a sensor's Manhattan reach r becomes the
  * axis-aligned square |u - us| <= r, |v - vs| <= r. The sole uncovered point sits one step outside
  * some square, so its u or v coordinate is us +/- (r + 1) or vs +/- (r + 1). Checking only those
  * candidate lines finds it without scanning the whole grid.
  */
private[day15] def distressBeacon(input: Input, bound: Long): Option[Position] =
  val (candidateUs, candidateVs) = candidateLines(input, bound)
  candidateUs.iterator.flatMap(u => uncoveredOnU(input, u, bound)).nextOption()
    .orElse(candidateVs.iterator.flatMap(v => uncoveredOnV(input, v, bound)).nextOption())

/** Rotated coordinates (u, v) = (x + y, x - y) for a position. */
private def rotated(position: Position): (Long, Long) =
  (position.x + position.y, position.x - position.y)

/** Every u and v line on which the sole uncovered point could lie. */
private def candidateLines(input: Input, bound: Long): (Seq[Long], Seq[Long]) =
  val candidateUs = input.sensors.flatMap { sensor =>
    val (us, _) = rotated(sensor.position)
    val step = coverageRadius(sensor) + 1
    Seq(us - step, us + step).filter(u => u >= 0 && u <= 2 * bound)
  }.distinct
  val candidateVs = input.sensors.flatMap { sensor =>
    val (_, vs) = rotated(sensor.position)
    val step = coverageRadius(sensor) + 1
    Seq(vs - step, vs + step).filter(v => v >= -bound && v <= bound)
  }.distinct
  (candidateUs, candidateVs)
end candidateLines

/** First parity-matched coordinate in [low, high] outside every merged inclusive span. */
private def firstUncovered(merged: Seq[Span], low: Long, high: Long): Option[Long] = merged
  .foldLeft(Option(low)) { (cursor, span) =>
    cursor.flatMap { current =>
      if current > high then None
      else if span.end < current || span.start > current then Some(current)
      else
        val after = span.end + 1
        Some(if (after & 1L) == (low & 1L) then after else after + 1)
    }
  }.filter(_ <= high)
end firstUncovered

/** Uncovered position on the fixed-u line, if the line crosses a gap in sensor coverage. */
private def uncoveredOnU(input: Input, u: Long, bound: Long): Option[Position] =
  val merged = mergeSpans(input.sensors.flatMap { sensor =>
    val (us, vs) = rotated(sensor.position)
    val radius = coverageRadius(sensor)
    Option.when(math.abs(u - us) <= radius)(Span(vs - radius, vs + radius))
  })
  val extent = math.min(u, 2 * bound - u)
  firstUncovered(merged, -extent, extent).map(v => Position((u + v) / 2, (u - v) / 2))
end uncoveredOnU

/** Uncovered position on the fixed-v line, if the line crosses a gap in sensor coverage. */
private def uncoveredOnV(input: Input, v: Long, bound: Long): Option[Position] =
  val merged = mergeSpans(input.sensors.flatMap { sensor =>
    val (us, vs) = rotated(sensor.position)
    val radius = coverageRadius(sensor)
    Option.when(math.abs(v - vs) <= radius)(Span(us - radius, us + radius))
  })
  val extent = math.abs(v)
  firstUncovered(merged, extent, 2 * bound - extent).map(u => Position((u + v) / 2, (u - v) / 2))
end uncoveredOnV
