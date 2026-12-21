package aoc2022.day03

import aoc2022.util.AocError

/** A single item type, identified by a lowercase or uppercase ASCII letter. */
opaque type Item = Char

private[day03] def itemValue(item: Item): Char = item

/** Parse one item-type letter; any other character is malformed input. */
private[day03] def parseItem(
    filename: String,
    lineNumber: Int,
    position: Int,
    char: Char,
): Either[AocError, Item] =
  def error(message: String): AocError = AocError
    .ParseError(filename, s"line $lineNumber, column ${position + 1}: $message: '$char'")

  if char >= 'a' && char <= 'z' then Right(char)
  else if char >= 'A' && char <= 'Z' then Right(char)
  else Left(error("expected an item letter"))
end parseItem

/** Lowercase a-z have priorities 1-26; uppercase A-Z have 27-52. */
def priority(item: Item): Int =
  val char = itemValue(item)
  if char >= 'a' && char <= 'z' then char - 'a' + 1 else char - 'A' + 27
