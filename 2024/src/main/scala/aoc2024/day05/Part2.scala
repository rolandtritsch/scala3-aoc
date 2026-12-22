package aoc2024.day05

import scala.annotation.tailrec

/** Sum the middle page numbers of the updates that are out of order, after reordering each
  * according to the rules.
  */
def part2(queue: PrintQueue): Int = queue.updates
  .withFilter(update => !isCorrectlyOrdered(queue.rules, update))
  .map(update => pageValue(middlePage(orderUpdate(queue.rules, update)))).sum

/** Return `update` with its pages in an order satisfying every applicable rule. */
private def orderUpdate(rules: Seq[OrderRule], update: Update): Update =
  Update(orderPages(rules, update.pages))

/** Topologically order `pages` so that every rule's earlier page comes first.
  *
  * Repeatedly picks a page that no remaining page must precede. The fallback keeps any cyclic
  * remainder in place, since puzzle rules are consistent.
  */
@tailrec
private def orderPages(
    rules: Seq[OrderRule],
    remaining: Seq[Page],
    ordered: Seq[Page] = Vector.empty,
): Seq[Page] =
  if remaining.isEmpty then ordered
  else
    remaining.find(candidate =>
      remaining.forall(other => other == candidate || !precedes(rules, other, candidate))
    ) match
      case Some(next) => orderPages(rules, remaining.filterNot(_ == next), ordered :+ next)
      case None       => ordered ++ remaining
end orderPages

/** Whether a rule requires `earlier` to be printed before `later`. */
private def precedes(rules: Seq[OrderRule], earlier: Page, later: Page): Boolean = rules
  .exists(rule => rule.earlier == earlier && rule.later == later)
