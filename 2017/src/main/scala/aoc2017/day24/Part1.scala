package aoc2017.day24

/** The strength of the strongest bridge that can be built from the components. */
def part1(components: Seq[Component]): Int = strongestBridge(components, 0, 0, Set.empty)

/** Search bridges reachable from `port` and report the strongest accumulated strength.
  *
  * `used` holds the indices of components already placed in the bridge; a bridge may stop at any
  * point, so the current strength is always a candidate before extending any further.
  */
def strongestBridge(components: Seq[Component], port: Int, strength: Int, used: Set[Int]): Int =
  components.indices.filterNot(used.contains)
    .flatMap(index => components(index).otherEnd(port).map(other => (index, other)))
    .foldLeft(strength) { (best, candidate) =>
      val (index, other) = candidate
      best.max(
        strongestBridge(components, other, strength + components(index).strength, used + index)
      )
    }
end strongestBridge
