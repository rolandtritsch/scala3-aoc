package aoc2020.day18

/** The two arithmetic operators appearing in a homework expression. */
enum Operator:
  case Add, Multiply
end Operator

/** Apply one operator to two already-evaluated operand values. */
def applyOperator(operator: Operator, left: Long, right: Long): Long = operator match
  case Operator.Add      => left + right
  case Operator.Multiply => left * right
