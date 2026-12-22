package aoc2025.day06

/** One column-aligned problem: its cells top to bottom and left to right, each holding a digit or a
  * blank, plus the operator printed beneath the block.
  */
final case class Problem(cells: Seq[Seq[Option[Int]]], operator: Operator)

/** Read the digits present in a run, given left to right, as a base-10 number. */
def digitsToNumber(digits: Seq[Int]): Long = digits
  .foldLeft(0L)((value, digit) => value * 10 + digit)

/** Combine a problem's numbers with its operator. */
def applyOperator(operator: Operator, numbers: Seq[Long]): Long = operator match
  case Operator.Add      => numbers.sum
  case Operator.Multiply => numbers.product
