package aoc2018.day07

import aoc2018.util.AocError

/** A single assembly step, identified by an uppercase letter. */
opaque type Step = Char

/** Parse one instruction letter into a [[Step]]; only `A` through `Z` are valid. */
def parseStep(filename: String, raw: String, lineNumber: Int): Either[AocError, Step] =
  if raw.length == 1 && raw.charAt(0) >= 'A' && raw.charAt(0) <= 'Z' then Right(raw.charAt(0))
  else Left(AocError.ParseError(filename, s"line $lineNumber: expected a step letter A-Z: $raw"))

/** The letter naming this step, for rendering the final order. */
private[day07] def stepName(step: Step): Char = step

/** Steps order alphabetically by their letter. */
given Ordering[Step] = Ordering.Char
