package aoc2017.day24

/** The strength of the strongest among the longest bridges that can be built.
  *
  * A longer bridge always beats a shorter one; when two bridges share the same length, the one with
  * the greater strength wins.
  */
def part2(components: Seq[Component]): Int =
  val longestFirst: (Bridge, Bridge) => Boolean =
    (a, b) => a.length > b.length || (a.length == b.length && a.strength > b.strength)
  bestBridge(components, 0, Bridge(0, 0), Set.empty, longestFirst).strength
