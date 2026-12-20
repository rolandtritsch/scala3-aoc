package aoc2020.day18

/** Sum of every expression evaluated left-to-right with equal operator precedence. */
def part1(input: Input): Long = input.expressions.map(evaluate).sum

/** Evaluate one expression, applying operators in written order regardless of kind. */
private def evaluate(expression: Expression): Long = expression match
  case Expression.Number(value)          => value
  case Expression.Operation(first, rest) => rest
      .foldLeft(evaluate(first)) { case (accumulator, (operator, operand)) =>
        applyOperator(operator, accumulator, evaluate(operand))
      }
end evaluate
