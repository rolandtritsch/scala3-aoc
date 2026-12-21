package aoc2021.day12

/** Count distinct paths from start to end that visit small caves at most once, except that a single
  * small cave may be visited a second time.
  *
  * The `usedRevisit` flag records whether the one permitted extra small-cave visit has already been
  * spent. Returning to `start` is never allowed because it must only appear at the beginning of a
  * path; reaching `end` terminates the search, so `end` can never be revisited either.
  */
def part2(input: Input): Long =
  def countFrom(current: Cave, visitedSmall: Set[Cave], usedRevisit: Boolean): Long =
    if current == input.end then 1L
    else
      input.connections.getOrElse(current, Seq.empty).map { next =>
        next.kind match
          case CaveKind.Big   => countFrom(next, visitedSmall, usedRevisit)
          case CaveKind.Small =>
            if next == input.start then 0L
            else if visitedSmall.contains(next) then
              if usedRevisit then 0L else countFrom(next, visitedSmall, true)
            else countFrom(next, visitedSmall + next, usedRevisit)
      }.sum
  end countFrom

  countFrom(input.start, Set(input.start), false)
end part2
