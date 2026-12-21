package aoc2022.day16

import aoc2022.util.AocError

/** A valve identifier: one or more uppercase ASCII letters. */
opaque type ValveName = String

/** The valve where the device starts; its flow rate is zero. */
val startValve: ValveName = "AA"

private[day16] def valveNameValue(name: ValveName): String = name

/** Parse one valve identifier, rejecting anything but uppercase ASCII letters. */
private[day16] def parseValveName(
    filename: String,
    lineNumber: Int,
    raw: String,
): Either[AocError, ValveName] =
  if raw.nonEmpty && raw.forall(char => char >= 'A' && char <= 'Z') then Right(raw)
  else Left(AocError.ParseError(filename, s"line $lineNumber: invalid valve name '$raw'"))
end parseValveName
