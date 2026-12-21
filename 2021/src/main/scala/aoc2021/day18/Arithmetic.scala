package aoc2021.day18

/** Add two snailfish numbers and reduce the pair. */
def add(left: SnailfishNumber, right: SnailfishNumber): SnailfishNumber =
  reduce(SnailfishNumber.Pair(left, right))

/** Repeatedly explode the leftmost deep pair or split the leftmost large regular until stable. */
private def reduce(number: SnailfishNumber): SnailfishNumber = explode(number, 0) match
  case Some(explosion) => reduce(explosion.result)
  case None            => split(number) match
      case Some(splitNumber) => reduce(splitNumber)
      case None              => number

/** The magnitude of a snailfish number: 3*left + 2*right at each pair. */
def magnitude(number: SnailfishNumber): Long = number match
  case SnailfishNumber.Regular(value)    => value.toLong
  case SnailfishNumber.Pair(left, right) => 3L * magnitude(left) + 2L * magnitude(right)

/** Explode the leftmost pair nested inside four or more pairs, if any. */
private def explode(number: SnailfishNumber, depth: Int): Option[Explosion] = number match
  case SnailfishNumber.Regular(_) => None
  case SnailfishNumber.Pair(SnailfishNumber.Regular(a), SnailfishNumber.Regular(b)) if depth >= 4 =>
    Some(Explosion(SnailfishNumber.Regular(0), Some(a), Some(b)))
  case SnailfishNumber.Pair(left, right) => explode(left, depth + 1) match
      case Some(explosion) =>
        val (newRight, remainingCarry) = addToLeftmost(right, explosion.rightCarry)
        Some(Explosion(
          SnailfishNumber.Pair(explosion.result, newRight),
          explosion.leftCarry,
          remainingCarry,
        ))
      case None => explode(right, depth + 1).map { explosion =>
          val (newLeft, remainingCarry) = addToRightmost(left, explosion.leftCarry)
          Explosion(
            SnailfishNumber.Pair(newLeft, explosion.result),
            remainingCarry,
            explosion.rightCarry,
          )
        }
end explode

/** Add `carry` to the leftmost regular in `number`, returning any carry that found no home. */
private def addToLeftmost(
    number: SnailfishNumber,
    carry: Option[Int],
): (SnailfishNumber, Option[Int]) = (number, carry) match
  case (current, None)                              => (current, None)
  case (SnailfishNumber.Regular(value), Some(a))    => (SnailfishNumber.Regular(value + a), None)
  case (SnailfishNumber.Pair(left, right), Some(a)) =>
    val (newLeft, leftCarry) = addToLeftmost(left, Some(a))
    leftCarry match
      case None            => (SnailfishNumber.Pair(newLeft, right), None)
      case Some(remaining) =>
        val (newRight, rightCarry) = addToLeftmost(right, Some(remaining))
        (SnailfishNumber.Pair(newLeft, newRight), rightCarry)
end addToLeftmost

/** Add `carry` to the rightmost regular in `number`, returning any carry that found no home. */
private def addToRightmost(
    number: SnailfishNumber,
    carry: Option[Int],
): (SnailfishNumber, Option[Int]) = (number, carry) match
  case (current, None)                              => (current, None)
  case (SnailfishNumber.Regular(value), Some(a))    => (SnailfishNumber.Regular(value + a), None)
  case (SnailfishNumber.Pair(left, right), Some(a)) =>
    val (newRight, rightCarry) = addToRightmost(right, Some(a))
    rightCarry match
      case None            => (SnailfishNumber.Pair(left, newRight), None)
      case Some(remaining) =>
        val (newLeft, leftCarry) = addToRightmost(left, Some(remaining))
        (SnailfishNumber.Pair(newLeft, newRight), leftCarry)
end addToRightmost

/** Split the leftmost regular >= 10 into its floor and ceil halves, if any. */
private def split(number: SnailfishNumber): Option[SnailfishNumber] = number match
  case SnailfishNumber.Regular(value) if value >= 10 =>
    Some(
      SnailfishNumber
        .Pair(SnailfishNumber.Regular(value / 2), SnailfishNumber.Regular(value - value / 2))
    )
  case SnailfishNumber.Regular(_)        => None
  case SnailfishNumber.Pair(left, right) => split(left) match
      case Some(newLeft) => Some(SnailfishNumber.Pair(newLeft, right))
      case None          => split(right).map(newRight => SnailfishNumber.Pair(left, newRight))
end split
