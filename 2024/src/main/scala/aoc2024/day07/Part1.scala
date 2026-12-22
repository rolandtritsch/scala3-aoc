package aoc2024.day07

/** Whether some left-to-right placement of `+` and `*` reaches an equation's test value. */
private def canMatch(equation: CalibrationEquation): Boolean = equation.operands match
  case first +: rest => reaches(equation.testValue, first, rest)
  case Seq()         => false

/** Search left-to-right placements. Positive operands mean values past the target never return. */
private def reaches(testValue: Long, accumulated: Long, remaining: Seq[Long]): Boolean =
  if accumulated > testValue then false
  else
    remaining match
      case Seq()        => accumulated == testValue
      case next +: rest => reaches(testValue, accumulated + next, rest) ||
        reaches(testValue, accumulated * next, rest)
end reaches

/** Sum the test values of the equations that `+` and `*` can satisfy. */
def part1(equations: Seq[CalibrationEquation]): Long = equations
  .collect { case equation if canMatch(equation) => equation.testValue }.sum
