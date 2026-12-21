package aoc2022.day03

/** A group of three Elves' rucksacks sharing exactly one badge item type. */
final case class RucksackGroup(first: Rucksack, second: Rucksack, third: Rucksack)
end RucksackGroup

/** All item types carried in a rucksack, both compartments included. */
private[day03] def rucksackItems(rucksack: Rucksack): Seq[Item] = rucksack.first ++ rucksack.second

/** Item types that appear in all three rucksacks, without duplicates. */
private[day03] def sharedAmongGroup(group: RucksackGroup): Seq[Item] = rucksackItems(group.first)
  .intersect(rucksackItems(group.second)).intersect(rucksackItems(group.third)).distinct
