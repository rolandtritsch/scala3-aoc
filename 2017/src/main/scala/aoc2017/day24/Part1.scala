package aoc2017.day24

/** The strength of the strongest bridge that can be built from the components. */
def part1(components: Seq[Component]): Int =
  val strongest: (Bridge, Bridge) => Boolean = (a, b) => a.strength > b.strength
  bestBridge(components, 0, Bridge(0, 0), Set.empty, strongest).strength
