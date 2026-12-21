package aoc2022.day15

/** An inclusive range of x coordinates on one row. */
final case class Span(start: Long, end: Long)
end Span

/** Number of integer positions in the span. */
def spanSize(span: Span): Long = span.end - span.start + 1

/** Whether the span contains the given x coordinate. */
def spanContains(span: Span, x: Long): Boolean = x >= span.start && x <= span.end

/** Merge overlapping or adjacent spans into a sorted, disjoint sequence. */
def mergeSpans(spans: Seq[Span]): Seq[Span] =
  val sorted = spans.sortBy(_.start)
  sorted.foldLeft(List.empty[Span]) {
    case (previous :: rest, span) if span.start <= previous.end + 1 =>
      Span(previous.start, math.max(previous.end, span.end)) :: rest
    case (merged, span) => span :: merged
  }.reverse
end mergeSpans
