package aoc2026.day11

/** A conditional expression that decides whether an instruction runs. */
enum Condition:
  /** `... if acc < limit`. */
  case LessThan(limit: Long)

  /** `... if acc > limit`. */
  case GreaterThan(limit: Long)
end Condition

/** Whether the condition holds for the given accumulator value. */
def holds(condition: Condition, acc: Long): Boolean = condition match
  case Condition.LessThan(limit)    => acc < limit
  case Condition.GreaterThan(limit) => acc > limit
