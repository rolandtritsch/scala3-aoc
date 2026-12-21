package aoc2021.day14

import aoc2021.util.AocError

/** Typed error for a polymer pair that has no insertion rule. */
private[day14] def missingRule(left: Element, right: Element): AocError = AocError
  .ValidationError(s"no insertion rule for pair '${elementValue(left)}${elementValue(right)}'")
