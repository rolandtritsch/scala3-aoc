package aoc2020.day19

import scala.annotation.tailrec

/** All concatenations of one or more `step` spans. */
private def repeatedSpans(step: Set[Span]): Set[Span] =
  @tailrec
  def loop(frontier: Set[Span], accumulated: Set[Span]): Set[Span] =
    val next = compose(frontier, step) diff accumulated
    if next.isEmpty then accumulated else loop(next, accumulated ++ next)
  loop(step, step)
end repeatedSpans

/** Spans matching n rule-42 chunks followed by n rule-31 chunks, for every n >= 1. */
private def balancedSpans(leftStep: Set[Span], rightStep: Set[Span]): Set[Span] =
  @tailrec
  def loop(left: Set[Span], right: Set[Span], accumulated: Set[Span]): Set[Span] =
    val nextAccumulated = accumulated ++ compose(left, right)
    val nextLeft = compose(left, leftStep)
    val nextRight = compose(rightStep, right)
    if nextLeft.isEmpty || nextRight.isEmpty then nextAccumulated
    else loop(nextLeft, nextRight, nextAccumulated)
  end loop
  loop(leftStep, rightStep, Set.empty)
end balancedSpans

/** Count messages that fully match rule 0 after replacing rules 8 and 11 with their recursive
  * forms: rule 8 is one or more rule 42s, and rule 11 is equal positive counts of rule 42 then rule 31.
  */
def part2(input: Input): Int =
  val acyclicRules = input.rules -- Set(8, 11)
  val order = topologicalOrder(acyclicRules)
  input.messages.count { message =>
    val baseSpans = spansFor(input.rules, order, message)
    val recursiveSpans = Map(
      8 -> repeatedSpans(baseSpans.getOrElse(42, Set.empty)),
      11 -> balancedSpans(baseSpans.getOrElse(42, Set.empty), baseSpans.getOrElse(31, Set.empty)),
    )
    val spans = spansFor(input.rules, order, message, baseSpans ++ recursiveSpans)
    spans.getOrElse(0, Set.empty).contains((0, message.length))
  }
end part2
