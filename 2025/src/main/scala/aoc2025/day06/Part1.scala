package aoc2025.day06

/** Add up every problem's total, reading each row of a block as one number. */
def part1(worksheet: Worksheet): Long = worksheet.problems.map(rowProblemTotal).sum

/** Evaluate one problem the part 1 way: each row of the block holds one number. */
private def rowProblemTotal(problem: Problem): Long =
  applyOperator(problem.operator, problem.cells.map(row => digitsToNumber(row.flatten)))
