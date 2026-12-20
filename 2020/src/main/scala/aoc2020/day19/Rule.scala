package aoc2020.day19

/** A rule for matching messages: either a single literal symbol or one or more alternative
  * sequences of sub-rule references.
  */
enum Rule:
  case Literal(symbol: Char)
  case Alternatives(options: Seq[Seq[Int]])
end Rule
