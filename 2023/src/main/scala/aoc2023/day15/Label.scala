package aoc2023.day15

import aoc2023.util.AocError

/** A lens label: one or more lowercase ASCII letters. */
opaque type Label = String

/** Parse a non-empty run of lowercase letters, reporting the step it came from. */
private[day15] def parseLabel(
    filename: String,
    raw: String,
    stepNumber: Int,
): Either[AocError, Label] =
  if raw.nonEmpty && raw.forall(char => char >= 'a' && char <= 'z') then Right(raw)
  else
    Left(AocError.ParseError(filename, s"step $stepNumber: expected a lowercase lens label: $raw"))
end parseLabel

private[day15] def labelText(label: Label): String = label
