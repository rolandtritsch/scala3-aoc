package aoc2023.day15

import aoc2023.util.AocError

/** A lens's focal length, a single digit from 1 to 9. */
opaque type FocalLength = Int

/** The instruction carried by a step: remove the label, or set its focal length. */
enum Operation:
  case Remove
  case Set(focalLength: FocalLength)
end Operation

/** The text of an operation as it appears in the initialization sequence. */
private[day15] def operationText(operation: Operation): String = operation match
  case Operation.Remove     => "-"
  case Operation.Set(value) => s"=$value"

private[day15] def focalLengthValue(focalLength: FocalLength): Int = focalLength

/** Parse a single focal-length digit, rejecting anything outside 1 to 9. */
private[day15] def parseFocalLength(
    filename: String,
    raw: String,
    stepNumber: Int,
): Either[AocError, FocalLength] =
  if raw.length == 1 && raw.charAt(0) >= '1' && raw.charAt(0) <= '9' then
    Right(raw.charAt(0).asDigit)
  else
    Left(
      AocError.ParseError(filename, s"step $stepNumber: expected a focal length from 1 to 9: $raw")
    )
end parseFocalLength
