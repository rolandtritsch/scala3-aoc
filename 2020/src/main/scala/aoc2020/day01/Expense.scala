package aoc2020.day01

/** A validated non-negative expense-report entry. */
opaque type Expense = Int

private[day01] def expense(value: Int): Expense = value

private[day01] def expenseValue(item: Expense): Int = item
