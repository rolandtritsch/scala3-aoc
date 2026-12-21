package aoc2022.day11

/** One monkey's validated inspection rules and initial item queue. */
final case class Monkey(
    id: MonkeyId,
    items: Seq[BigInt],
    operation: Operation,
    divisor: BigInt,
    ifTrue: MonkeyId,
    ifFalse: MonkeyId,
)
