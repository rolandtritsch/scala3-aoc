package aoc2020.day19

/** Count messages that completely match rule 0 under the acyclic part-1 rules. */
def part1(input: Input): Int =
  val order = topologicalOrder(input.rules)
  input.messages.count { message =>
    val spans = spansFor(input.rules, order, message)
    spans.getOrElse(0, Set.empty).contains((0, message.length))
  }
end part1
