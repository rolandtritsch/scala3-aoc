package aoc2022.day19

import aoc2022.util.AocError

/** A blueprint's puzzle id, used as the quality-level multiplier. */
opaque type BlueprintId = Int

private[day19] def blueprintIdValue(id: BlueprintId): Int = id

/** Parse a positive blueprint id. */
private[day19] def parseBlueprintId(
    filename: String,
    lineNumber: Int,
    raw: String,
): Either[AocError, BlueprintId] = raw.toIntOption.filter(_ > 0)
  .toRight(AocError.ParseError(filename, s"line $lineNumber: invalid blueprint id '$raw'"))
end parseBlueprintId
