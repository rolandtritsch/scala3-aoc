package aoc2020.day19

/** The parsed puzzle input: rules keyed by id, and the messages to test against rule 0. */
final case class Input(rules: Map[Int, Rule], messages: Seq[String])
