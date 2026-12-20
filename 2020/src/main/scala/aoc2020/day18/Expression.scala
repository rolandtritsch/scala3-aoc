package aoc2020.day18

/** A homework expression: a literal number, or a parenthesised operator chain.
  *
  * An `Operation` keeps its operators flat (`first op1 operand1 op2 operand2 ...`), so both parts
  * can evaluate the same parsed tree with their own precedence rules instead of parsing twice.
  */
enum Expression:
  case Number(value: Long)
  case Operation(first: Expression, rest: Seq[(Operator, Expression)])
end Expression
