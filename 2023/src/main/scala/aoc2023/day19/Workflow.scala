package aoc2023.day19

/** A named ordered list of rules; the first matching rule is applied. */
case class Workflow(name: String, rules: Seq[Rule])
