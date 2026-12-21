package aoc2021.day08

/** A signal pattern: the set of wires lit at once for one digit. */
opaque type Pattern = Set[Segment]

private[day08] def pattern(segments: Set[Segment]): Pattern = segments

/** Number of lit wires in a pattern. */
private[day08] def patternSize(p: Pattern): Int = p.size

/** True when every wire lit in `inner` is also lit in `outer`. */
private[day08] def patternIncludes(outer: Pattern, inner: Pattern): Boolean = inner.subsetOf(outer)

/** Parse one contiguous signal pattern, rejecting unknown letters and repeated wires. */
private[day08] def parsePattern(text: String): Option[Pattern] =
  if text.isEmpty then None
  else
    text.foldLeft[Option[Set[Segment]]](Some(Set.empty)) { (accumulated, letter) =>
      for
        segments <- accumulated
        segment <- parseSegment(letter) if !segments.contains(segment)
      yield segments + segment
    }.map(pattern)
end parsePattern
