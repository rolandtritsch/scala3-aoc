package aoc2023.day08

import aoc2023.util.AocError

opaque type Node = String

/** Parse a three-character uppercase letter or digit node label. */
private[day08] def parseNode(
    filename: String,
    raw: String,
    lineNumber: Int,
): Either[AocError, Node] =
  if raw.length == 3 && raw.forall(isNodeLabelChar) then Right(raw)
  else
    Left(AocError.ParseError(
      filename,
      s"line $lineNumber: expected a three-character uppercase alphanumeric node label: $raw",
    ))
end parseNode

/** True for the uppercase letters and digits allowed in a node label. */
private def isNodeLabelChar(char: Char): Boolean =
  (char >= 'A' && char <= 'Z') || (char >= '0' && char <= '9')

private[day08] def nodeLabel(node: Node): String = node

/** True when the node label ends with the given letter; labels are three characters by
  * construction.
  */
private[day08] def nodeEndsWith(node: Node, letter: Char): Boolean = nodeLabel(node).charAt(2) ==
  letter

/** Where part 1 starts, fixed by the puzzle statement. */
private[day08] val startNode: Node = "AAA"

/** Where part 1 must finish, fixed by the puzzle statement. */
private[day08] val goalNode: Node = "ZZZ"
