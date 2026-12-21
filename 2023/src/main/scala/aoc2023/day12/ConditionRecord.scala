package aoc2023.day12

/** One row's spring conditions paired with the sizes of its contiguous damaged groups. */
final case class ConditionRecord(springs: Seq[SpringState], damagedGroups: Seq[Int])
