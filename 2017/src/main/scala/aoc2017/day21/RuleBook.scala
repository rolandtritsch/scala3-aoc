package aoc2017.day21

/** The artist's book of enhancement rules, keyed by every rotation/flip of each input pattern. */
final case class RuleBook(byPattern: Map[String, Grid]):

  /** Look up the enhanced grid for a pattern, checking every orientation of the input. */
  def enhance(input: Grid): Option[Grid] = byPattern.get(input.pattern)
end RuleBook

object RuleBook:

  /** Expand each rule's input into all eight orientations so a lookup needs no live transforms. */
  def fromRules(rules: Seq[Rule]): RuleBook =
    val entries = rules.flatMap(rule => Grid.orientations(rule.input).map(_.pattern -> rule.output))
    RuleBook(entries.toMap)

end RuleBook
