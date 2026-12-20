package aoc2020.day08

/** How a run of a boot program stopped. */
enum Outcome:
  case Terminated(accumulator: Int)
  case Looped(accumulator: Int)
end Outcome
