package aoc2020.day19

/** Matched spans `(start, end)` for one rule over a single message. */
type Span = (Int, Int)

/** Every single-character match of a literal symbol. */
def literalSpans(symbol: Char, message: String): Set[Span] = message.zipWithIndex
  .collect { case (character, index) if character == symbol => (index, index + 1) }.toSet

/** Concatenate two span relations. */
def compose(left: Set[Span], right: Set[Span]): Set[Span] =
  // Index the right relation by start so composition only walks matching continuations.
  val endsByStart = right.groupMap((start, _) => start)((_, end) => end)
  left.flatMap((start, middle) => endsByStart.getOrElse(middle, Set.empty).map(end => (start, end)))

/** Match a sequence of sub-rules from every possible starting position. */
def sequenceSpans(ruleIds: Seq[Int], spans: Map[Int, Set[Span]], length: Int): Set[Span] =
  val identity = (0 to length).map(index => (index, index)).toSet
  ruleIds
    .foldLeft(identity)((current, ruleId) => compose(current, spans.getOrElse(ruleId, Set.empty)))

/** Match one rule using already-computed sub-rule spans. */
def ruleSpans(rule: Rule, spans: Map[Int, Set[Span]], message: String): Set[Span] = rule match
  case Rule.Literal(symbol)       => literalSpans(symbol, message)
  case Rule.Alternatives(options) => options
      .flatMap(sequence => sequenceSpans(sequence, spans, message.length)).toSet

/** Compute spans for each rule in the given topological order, starting from `initial`. */
def spansFor(
    rules: Map[Int, Rule],
    order: Seq[Int],
    message: String,
    initial: Map[Int, Set[Span]] = Map.empty,
): Map[Int, Set[Span]] = order.foldLeft(initial) { (spans, ruleId) =>
  // ruleId comes from the caller's rule set, so rules(ruleId) is safe by construction.
  spans.updated(ruleId, ruleSpans(rules(ruleId), spans, message))
}
end spansFor
