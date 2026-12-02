package aoc2017.day24

/** A bridge built from components, described by its length and total strength. */
final case class Bridge(length: Int, strength: Int)
end Bridge

/** Search bridges reachable from `port` and keep the best one according to `better`.
  *
  * `used` holds the indices of components already placed; a bridge may stop at any point, so the
  * current bridge is always a candidate before extending further. `better` decides which of two
  * bridges wins a comparison.
  */
def bestBridge(
    components: Seq[Component],
    port: Int,
    bridge: Bridge,
    used: Set[Int],
    better: (Bridge, Bridge) => Boolean,
): Bridge = components.indices.filterNot(used.contains)
  .flatMap(index => components(index).otherEnd(port).map(other => (index, other)))
  .foldLeft(bridge) { (best, candidate) =>
    val (index, other) = candidate
    val extended = bestBridge(
      components,
      other,
      Bridge(bridge.length + 1, bridge.strength + components(index).strength),
      used + index,
      better,
    )
    if better(extended, best) then extended else best
  }
end bestBridge
