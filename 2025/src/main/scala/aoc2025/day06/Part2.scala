package aoc2025.day06

/** Add up every problem's total, reading each column of a block as one number, right to left. */
def part2(worksheet: Worksheet): Long = worksheet.problems.map(columnProblemTotal).sum

/** Evaluate one problem the part 2 way: each column holds one number, read top to bottom. */
private def columnProblemTotal(problem: Problem): Long = applyOperator(
  problem.operator,
  problem.cells.transpose.reverse.map(column => digitsToNumber(column.flatten)),
)
