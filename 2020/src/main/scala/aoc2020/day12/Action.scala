package aoc2020.day12

/** One validated navigation instruction from the ferry's malfunctioning computer. */
enum Action:
  case North(units: Int)
  case South(units: Int)
  case East(units: Int)
  case West(units: Int)
  case TurnLeft(degrees: Int)
  case TurnRight(degrees: Int)
  case Forward(units: Int)
end Action
