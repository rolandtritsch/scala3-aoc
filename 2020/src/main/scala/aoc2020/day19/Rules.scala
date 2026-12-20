package aoc2020.day19

import scala.annotation.tailrec

/** The rule ids referenced by a rule, in declaration order. */
def references(rule: Rule): Seq[Int] = rule match
  case Rule.Literal(_)            => Seq.empty
  case Rule.Alternatives(options) => options.flatten

/** Order rule ids so every rule appears after all of its referenced rules.
  *
  * Stops early and returns a partial order when the rules contain a cycle; callers validate the
  * result's length against the number of rules.
  */
def topologicalOrder(rules: Map[Int, Rule]): Seq[Int] =
  @tailrec
  def loop(remaining: Set[Int], sorted: Seq[Int]): Seq[Int] =
    val ready = remaining.toSeq
      .filter(id => references(rules(id)).forall(dep => !remaining.contains(dep))).sorted
    if ready.isEmpty then sorted else loop(remaining -- ready, sorted ++ ready)

  loop(rules.keySet, Seq.empty)
end topologicalOrder
