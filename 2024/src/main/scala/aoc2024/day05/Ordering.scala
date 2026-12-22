package aoc2024.day05

/** Whether `update` prints every page before the pages it must precede under `rules`.
  *
  * A rule whose pages are not both in the update does not apply.
  */
def isCorrectlyOrdered(rules: Seq[OrderRule], update: Update): Boolean =
  val positions = update.pages.zipWithIndex.toMap
  rules.forall { rule =>
    (positions.get(rule.earlier), positions.get(rule.later)) match
      case (Some(earlier), Some(later)) => earlier < later
      case _                            => true
  }
end isCorrectlyOrdered
