package aoc2020.day18

/** Sum of every expression evaluated with addition binding tighter than multiplication. */
def part2(input: Input): Long = input.expressions.map(evaluateAdvanced).sum

/** Evaluate one expression, summing each addition run before multiplying the run totals.
  *
  * A flat chain `first op1 operand1 op2 operand2 ...` splits into multiplication groups at every
  * `Operator.Multiply`. `sum` accumulates the current addition run, while `product` holds the
  * product of all completed runs; the final result multiplies `product` by the last run's `sum`.
  */
private def evaluateAdvanced(expression: Expression): Long = expression match
  case Expression.Number(value)          => value
  case Expression.Operation(first, rest) =>
    val (sum, product) = rest.foldLeft((evaluateAdvanced(first), 1L)) {
      case ((sum, product), (Operator.Add, operand)) => (sum + evaluateAdvanced(operand), product)
      case ((sum, product), (Operator.Multiply, operand)) =>
        (evaluateAdvanced(operand), product * sum)
    }
    product * sum
end evaluateAdvanced
