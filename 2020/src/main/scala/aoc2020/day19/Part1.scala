package aoc2020.day19

/** Matched spans `(start, end)` for one rule over a single message. */
private type Span = (Int, Int)

private def literalSpans(symbol: Char, message: String): Set[Span] = message.zipWithIndex
  .collect { case (character, index) if character == symbol => (index, index + 1) }.toSet

private def compose(left: Set[Span], right: Set[Span]): Set[Span] =
  // Index the right relation by start so composition only walks matching continuations.
  val endsByStart = right.groupMap((start, _) => start)((_, end) => end)
  left.flatMap((start, middle) => endsByStart.getOrElse(middle, Set.empty).map(end => (start, end)))

private def sequenceSpans(ruleIds: Seq[Int], spans: Map[Int, Set[Span]], length: Int): Set[Span] =
  val identity = (0 to length).map(index => (index, index)).toSet
  ruleIds
    .foldLeft(identity)((current, ruleId) => compose(current, spans.getOrElse(ruleId, Set.empty)))

private def ruleSpans(rule: Rule, spans: Map[Int, Set[Span]], message: String): Set[Span] =
  rule match
    case Rule.Literal(symbol)       => literalSpans(symbol, message)
    case Rule.Alternatives(options) => options
        .flatMap(sequence => sequenceSpans(sequence, spans, message.length)).toSet

private def spansFor(rules: Map[Int, Rule], order: Seq[Int], message: String): Map[Int, Set[Span]] =
  order.foldLeft(Map.empty[Int, Set[Span]]) { (spans, ruleId) =>
    // ruleId comes from rules.keySet, so rules(ruleId) is safe by construction.
    spans.updated(ruleId, ruleSpans(rules(ruleId), spans, message))
  }

/** Count messages that completely match rule 0 under the acyclic part-1 rules. */
def part1(input: Input): Int =
  val order = topologicalOrder(input.rules)
  input.messages.count { message =>
    val spans = spansFor(input.rules, order, message)
    spans.getOrElse(0, Set.empty).contains((0, message.length))
  }
end part1
