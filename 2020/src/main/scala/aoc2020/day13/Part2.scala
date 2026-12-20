package aoc2020.day13

/** Find the earliest timestamp at which each listed bus departs at its offset; `None` when the
  * schedule has no solution or the timestamp does not fit in a `Long`.
  */
def part2(input: Input): Option[Long] = mergeAll(input.buses)
  .flatMap(congruence => Option.when(congruence.residue.isValidLong)(congruence.residue.toLong))

private def mergeAll(buses: Seq[ScheduledBus]): Option[Congruence] =
  @scala.annotation.tailrec
  def loop(remaining: Seq[ScheduledBus], current: Congruence): Option[Congruence] = remaining match
    case Seq()             => Some(current)
    case scheduled +: tail => merge(current, scheduled) match
        case Some(next) => loop(tail, next)
        case None       => None
  loop(buses, Congruence(BigInt(0), BigInt(1)))
end mergeAll

/** Merge `t + offset = 0 (mod interval)` into the running congruence using the generalized Chinese
  * Remainder Theorem; `None` when the residues disagree modulo the shared divisor.
  */
private def merge(current: Congruence, scheduled: ScheduledBus): Option[Congruence] =
  val interval = BigInt(scheduled.bus.interval)
  val target = normalize(BigInt(-scheduled.offset), interval)
  val divisor = current.modulus.gcd(interval)
  val difference = target - current.residue
  if difference % divisor != 0 then None
  else
    val reducedInterval = interval / divisor
    val reducedModulus = current.modulus / divisor
    val (_, inverse) = extendedGcd(reducedModulus, reducedInterval)
    val step = normalize((difference / divisor) * inverse, reducedInterval)
    val combinedModulus = current.modulus * reducedInterval
    Some(Congruence(
      normalize(current.residue + current.modulus * step, combinedModulus),
      combinedModulus,
    ))
end merge

/** Shortest non-negative representative of `value` modulo the positive `modulus`. */
private def normalize(value: BigInt, modulus: BigInt): BigInt =
  val remainder = value % modulus
  if remainder < 0 then remainder + modulus else remainder

/** Return `(gcd(a, b), x)` with `a * x = gcd(a, b) (mod b)` for positive `a` and `b`. */
private def extendedGcd(a: BigInt, b: BigInt): (BigInt, BigInt) =
  @scala.annotation.tailrec
  def loop(r0: BigInt, r1: BigInt, s0: BigInt, s1: BigInt): (BigInt, BigInt) =
    if r1 == 0 then (r0, s0)
    else
      val quotient = r0 / r1
      loop(r1, r0 - quotient * r1, s1, s0 - quotient * s1)
  loop(a, b, BigInt(1), BigInt(0))
end extendedGcd
