package aoc2023.day08

import scala.annotation.tailrec

/** The letter that marks a ghost's starting node. */
private val ghostStartLetter: Char = 'A'

/** The letter that marks a node a ghost wants to stand on. */
private val ghostGoalLetter: Char = 'Z'

/** Steps until every ghost starting on a node ending with A stands on a node ending with Z.
  *
  * Each ghost walks the (node, instruction index) state space deterministically, so its states
  * repeat after finitely many steps. Its Z-node arrivals are therefore periodic, and the whole
  * flock first arrives together at the least common multiple of the ghosts' first arrivals,
  * provided every ghost repeats that arrival in each cycle. Each candidate is checked against every
  * ghost's recorded cycle, so a map whose cycles do not align reports None.
  */
def part2(wasteland: Wasteland): Option[Long] =
  val starts = wasteland.routes.keys.filter(node => nodeEndsWith(node, ghostStartLetter)).toSeq
    .sortBy(nodeLabel)
  for
    _ <- Option.when(wasteland.instructions.nonEmpty && starts.nonEmpty)(())
    paths <- sequence(starts.map(start => walkGhost(wasteland, start, 0, Map.empty, Vector.empty)))
    firstHits <- sequence(paths.map(firstHit))
    candidate <- leastCommonMultiple(firstHits)
    _ <- Option.when(paths.forall(path => arrivesAtGoal(path, candidate)))(())
  yield candidate
end part2

/** Walk from `start` until a state repeats, recording which steps land on a Z node. */
@tailrec
private def walkGhost(
    wasteland: Wasteland,
    node: Node,
    instructionIndex: Int,
    seen: Map[(Node, Int), Int],
    arrivals: Vector[Boolean],
): Option[GhostPath] = seen.get((node, instructionIndex)) match
  case Some(cycleStart) => Some(GhostPath(arrivals.take(cycleStart), arrivals.drop(cycleStart)))
  case None             =>
    // The index stays in bounds because it is reduced modulo the non-empty instruction count.
    step(wasteland, node, wasteland.instructions(instructionIndex)) match
      case None       => None
      case Some(next) => walkGhost(
          wasteland,
          next,
          (instructionIndex + 1) % wasteland.instructions.length,
          seen.updated((node, instructionIndex), seen.size),
          arrivals :+ nodeEndsWith(node, ghostGoalLetter),
        )
end walkGhost

/** First step at which the ghost stands on a node ending with Z, if it ever does. */
private def firstHit(path: GhostPath): Option[Long] =
  val prefixIndex = path.prefix.indexOf(true)
  if prefixIndex >= 0 then Some(prefixIndex.toLong)
  else
    val cycleIndex = path.cycle.indexOf(true)
    Option.when(cycleIndex >= 0)(path.prefix.length.toLong + cycleIndex.toLong)
end firstHit

/** True when the ghost stands on a node ending with Z after the given number of steps. */
private def arrivesAtGoal(path: GhostPath, steps: Long): Boolean =
  // The walk always records at least one repeating state, so the cycle is non-empty; the
  // comparisons keep either index inside its slice before it is used.
  if steps < path.prefix.length.toLong then path.prefix(steps.toInt)
  else path.cycle(((steps - path.prefix.length) % path.cycle.length).toInt)

/** Collect a sequence of optional values, returning None as soon as one of them is None. */
private def sequence[A](options: Seq[Option[A]]): Option[Seq[A]] = options
  .foldLeft[Option[Seq[A]]](Some(Seq.empty)) { (acc, option) =>
    for
      values <- acc
      value <- option
    yield values :+ value
  }
end sequence

/** Least common multiple of the given positive counts, or None when it overflows a Long. */
private def leastCommonMultiple(values: Seq[Long]): Option[Long] = values
  .foldLeft[Option[Long]](Some(1L)) { (acc, value) =>
    for
      current <- acc if value > 0
      divisor = greatestCommonDivisor(current, value)
      reduced = current / divisor if reduced <= Long.MaxValue / value
    yield reduced * value
  }
end leastCommonMultiple

/** Greatest common divisor of two non-negative counts. */
@tailrec
private def greatestCommonDivisor(a: Long, b: Long): Long =
  if b == 0 then a else greatestCommonDivisor(b, a % b)
