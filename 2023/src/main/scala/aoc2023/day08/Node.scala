package aoc2023.day08

import aoc2023.util.AocError

opaque type Node = String

/** Parse a three-letter uppercase node label. */
private[day08] def parseNode(
    filename: String,
    raw: String,
    lineNumber: Int,
): Either[AocError, Node] =
  if raw.length == 3 && raw.forall(char => char >= 'A' && char <= 'Z') then Right(raw)
  else
    Left(AocError.ParseError(
      filename,
      s"line $lineNumber: expected a three-letter uppercase node label: $raw",
    ))
end parseNode

private[day08] def nodeLabel(node: Node): String = node

/** Where part 1 starts, fixed by the puzzle statement. */
private[day08] val startNode: Node = "AAA"

/** Where part 1 must finish, fixed by the puzzle statement. */
private[day08] val goalNode: Node = "ZZZ"
