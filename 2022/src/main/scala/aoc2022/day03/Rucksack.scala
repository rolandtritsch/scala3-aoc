package aoc2022.day03

/** A rucksack split into its two equal-sized compartments. */
final case class Rucksack(first: Seq[Item], second: Seq[Item])
end Rucksack

/** Item types that appear in both compartments, without duplicates. */
private[day03] def sharedItems(rucksack: Rucksack): Seq[Item] = rucksack.first
  .intersect(rucksack.second).distinct
