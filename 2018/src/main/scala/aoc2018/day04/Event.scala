package aoc2018.day04

/** An event observed in the guard log. */
enum Event:
  case BeginShift(guardId: Int)
  case FallAsleep
  case WakeUp
end Event
