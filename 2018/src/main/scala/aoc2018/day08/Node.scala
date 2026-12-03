package aoc2018.day08

import aoc2018.util.AocError

/** A license-file tree node: its child nodes followed by its own metadata entries. */
final case class Node(children: Seq[Node], metadata: Seq[Int])

/** Parse the space-separated license file into its root node. */
def parse(filename: String, input: String): Either[AocError, Node] =
  val tokens = input.trim.split("\\s+").toSeq.filter(_.nonEmpty)
  if tokens.isEmpty then Left(AocError.ParseError(filename, "expected a license file"))
  else
    for
      numbers <- parseNumbers(filename, tokens)
      (node, consumed) <- parseNode(filename, numbers, 0)
      _ <- allConsumed(filename, numbers, consumed)
    yield node
end parse

private def allConsumed(
    filename: String,
    numbers: Vector[Int],
    consumed: Int,
): Either[AocError, Unit] =
  if consumed == numbers.size then Right(())
  else Left(AocError.ParseError(filename, "unexpected trailing input after the root node"))
end allConsumed

private def parseNumbers(filename: String, tokens: Seq[String]): Either[AocError, Vector[Int]] =
  tokens.zipWithIndex.foldLeft[Either[AocError, Vector[Int]]](Right(Vector.empty)) {
    case (Right(numbers), (token, index)) => token.toIntOption.filter(_ >= 0) match
        case Some(value) => Right(numbers :+ value)
        case None        => Left(
            AocError
              .ParseError(filename, s"entry ${index + 1} must be a non-negative integer: $token")
          )
    case (left, _) => left
  }
end parseNumbers

private def parseNode(
    filename: String,
    numbers: Vector[Int],
    index: Int,
): Either[AocError, (Node, Int)] =
  for
    childCount <- numberAt(filename, numbers, index, "child count")
    metadataCount <- numberAt(filename, numbers, index + 1, "metadata count")
    parsed <- parseChildren(filename, numbers, childCount, index + 2)
    (children, metadataStart) = parsed
    metadata <- metadataAt(filename, numbers, metadataStart, metadataCount)
  yield (Node(children, metadata), metadataStart + metadataCount)
end parseNode

private def parseChildren(
    filename: String,
    numbers: Vector[Int],
    childCount: Int,
    start: Int,
): Either[AocError, (Vector[Node], Int)] = (0 until childCount)
  .foldLeft[Either[AocError, (Vector[Node], Int)]](Right((Vector.empty, start))) { case (acc, _) =>
    acc.flatMap { case (children, cursor) =>
      parseNode(filename, numbers, cursor).map { case (child, next) => (children :+ child, next) }
    }
  }
end parseChildren

private def numberAt(
    filename: String,
    numbers: Vector[Int],
    index: Int,
    field: String,
): Either[AocError, Int] =
  if index >= numbers.size then
    Left(AocError.ParseError(filename, s"missing $field at index ${index + 1}"))
  else Right(numbers(index))
end numberAt

private def metadataAt(
    filename: String,
    numbers: Vector[Int],
    start: Int,
    count: Int,
): Either[AocError, Seq[Int]] =
  val finish = start + count
  if finish > numbers.size then
    Left(AocError.ParseError(filename, s"node metadata exceeds input at index ${start + 1}"))
  else Right(numbers.slice(start, finish))
end metadataAt
