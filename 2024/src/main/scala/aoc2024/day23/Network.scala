package aoc2024.day23

import aoc2024.util.AocError

/** Validated undirected LAN map: each computer mapped to its directly connected peers. */
final case class Network(neighbors: Map[Computer, Set[Computer]])

/** Whether two computers are directly connected in the network. */
def connected(network: Network, first: Computer, second: Computer): Boolean = network.neighbors
  .get(first).exists(_.contains(second))

/** Parse one `xx-yy` connection per line, rejecting blank, malformed, or whitespace-bearing input.
  */
def parse(filename: String, input: String): Either[AocError, Network] =
  val lines = input.linesIterator.toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one connection"))
  else
    lines.zipWithIndex.foldLeft[Either[AocError, Map[Computer, Set[Computer]]]](Right(Map.empty)) {
      case (acc, (line, index)) => acc.flatMap { neighbors =>
          parseLine(filename, index + 1, line).map { case (first, second) =>
            neighbors.updated(first, neighbors.getOrElse(first, Set.empty) + second)
              .updated(second, neighbors.getOrElse(second, Set.empty) + first)
          }
        }
    }.map(neighbors => Network(neighbors))
end parse

/** Parse one connection line of the form `xx-yy`. */
private def parseLine(
    filename: String,
    lineNumber: Int,
    line: String,
): Either[AocError, (Computer, Computer)] =
  if line.isEmpty then Left(AocError.ParseError(filename, s"line $lineNumber: empty line"))
  else if line.exists(_.isWhitespace) then
    Left(AocError.ParseError(
      filename,
      s"line $lineNumber: unexpected whitespace at column ${line.indexWhere(_.isWhitespace) + 1}",
    ))
  else if line.length != 5 || line.charAt(2) != '-' then
    Left(AocError.ParseError(filename, s"line $lineNumber: expected a connection like 'kh-tc'"))
  else
    val first = line.substring(0, 2)
    val second = line.substring(3, 5)
    if !first.forall(isLowerLetter) || !second.forall(isLowerLetter) then
      Left(
        AocError
          .ParseError(filename, s"line $lineNumber: computer names must be two lowercase letters")
      )
    else if first == second then
      Left(
        AocError.ParseError(filename, s"line $lineNumber: connection links a computer to itself")
      )
    else Right((Computer(first), Computer(second)))
end parseLine

/** Whether a character is a lowercase ASCII letter. */
private def isLowerLetter(char: Char): Boolean = char >= 'a' && char <= 'z'
