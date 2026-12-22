package aoc2024.day05

/** A rule that `earlier` must be printed before `later` when both pages are in an update. */
final case class OrderRule(earlier: Page, later: Page)
