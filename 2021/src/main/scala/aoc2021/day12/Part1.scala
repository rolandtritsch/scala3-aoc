package aoc2021.day12

/** Count distinct paths from start to end that visit each small cave at most once.
  *
  * Big caves may be revisited, so only small caves enter the visited set. Valid puzzle inputs
  * contain no cycle made solely of big caves, which keeps the search finite.
  */
def part1(input: Input): Long =
  def countFrom(current: Cave, visitedSmall: Set[Cave]): Long =
    if current == input.end then 1L
    else
      input.connections.getOrElse(current, Seq.empty).map { next =>
        next.kind match
          case CaveKind.Big   => countFrom(next, visitedSmall)
          case CaveKind.Small =>
            if visitedSmall.contains(next) then 0L else countFrom(next, visitedSmall + next)
      }.sum
  end countFrom

  countFrom(input.start, Set(input.start))
end part1
