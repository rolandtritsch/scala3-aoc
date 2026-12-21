package aoc2022.day21

import aoc2022.util.AocError

/** A monkey identifier: one or more lowercase ASCII letters. */
opaque type MonkeyName = String

/** The monkey whose yelled number the puzzle asks for. */
val rootName: MonkeyName = "root"

/** The monkey that turns out to be you, whose number part 2 solves for. */
val humnName: MonkeyName = "humn"

private[day21] def nameValue(name: MonkeyName): String = name

/** Parse one monkey identifier, rejecting anything but lowercase ASCII letters. */
private[day21] def parseMonkeyName(
    filename: String,
    lineNumber: Int,
    raw: String,
): Either[AocError, MonkeyName] =
  if raw.nonEmpty && raw.forall(char => char >= 'a' && char <= 'z') then Right(raw)
  else Left(AocError.ParseError(filename, s"line $lineNumber: invalid monkey name '$raw'"))
end parseMonkeyName
