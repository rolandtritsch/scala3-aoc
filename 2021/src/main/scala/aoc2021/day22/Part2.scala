package aoc2021.day22

/** The number of cubes contained in a cuboid. */
private def volume(cuboid: Cuboid): Long = (cuboid.x.hi - cuboid.x.lo + 1).toLong *
  (cuboid.y.hi - cuboid.y.lo + 1).toLong * (cuboid.z.hi - cuboid.z.lo + 1).toLong

/** Add `(cuboid, delta)` to the signed decomposition terms, dropping zero coefficients. */
private def applyDelta(terms: Map[Cuboid, Long], cuboid: Cuboid, delta: Long): Map[Cuboid, Long] =
  val total = terms.getOrElse(cuboid, 0L) + delta
  if total == 0L then terms - cuboid else terms.updated(cuboid, total)

/** Count every cube left on over the entire integer grid, without clipping to the initialization
  * region.
  */
def part2(input: Input): Long =
  val terms = input.steps.foldLeft(Map.empty[Cuboid, Long]) { (current, step) =>
    val overlaps = current.toSeq.foldLeft(Map.empty[Cuboid, Long]) { case (acc, (cuboid, sign)) =>
      cuboid.intersect(step.cuboid) match
        case Some(intersection) => applyDelta(acc, intersection, -sign)
        case None               => acc
    }
    val withStep = step.action match
      case Action.On  => applyDelta(overlaps, step.cuboid, 1L)
      case Action.Off => overlaps
    withStep.foldLeft(current) { case (acc, (cuboid, delta)) => applyDelta(acc, cuboid, delta) }
  }
  terms.toSeq.map((cuboid, sign) => sign * volume(cuboid)).sum
end part2
