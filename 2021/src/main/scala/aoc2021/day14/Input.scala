package aoc2021.day14

/** A validated Day14 input: the starting polymer template and pair insertion rules. */
final case class Input(template: Seq[Element], rules: Map[Pair, Element])
