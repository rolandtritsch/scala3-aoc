package aoc2018.day05

/** Fully reduce a polymer: repeatedly remove adjacent reacting pairs until none remain. */
def fullyReact(units: Seq[PolymerUnit]): Seq[PolymerUnit] =
  // A List acts as a stack, giving O(1) push and pop while pairing reactions.
  units.foldLeft(List.empty[PolymerUnit]) { (stack, unit) =>
    stack match
      case head :: tail if reactsWith(head, unit) => tail
      case _                                      => unit :: stack
  }.reverse
end fullyReact
