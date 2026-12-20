package aoc2020.day07

/** One rule: the bags that a given bag color must directly contain. */
final case class BagRule(color: BagColor, contents: Seq[BagCount])
