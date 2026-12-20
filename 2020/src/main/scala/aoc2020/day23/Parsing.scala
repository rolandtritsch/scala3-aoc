package aoc2020.day23

import aoc2020.util.AocError

/** Parse a single line of digit labels into a validated circle of contiguous labels 1..n. */
def parse(filename: String, input: String): Either[AocError, Input] =
  val text = input.trim
  if text.isEmpty then Left(AocError.ParseError(filename, "expected a non-empty cup labeling"))
  else
    for
      labels <- parseLabels(filename, text)
      validated <- validateLabels(filename, labels)
    yield Input(validated.map(cup))
end parse

private def parseLabels(filename: String, text: String): Either[AocError, Seq[Int]] =
  val invalid = text.zipWithIndex.find { case (char, _) => char < '1' || char > '9' }
  invalid match
    case Some((char, index)) => Left(AocError.ParseError(
        filename,
        s"character ${index + 1}: expected a cup label digit 1-9, got '$char'",
      ))
    case None => Right(text.toSeq.map(char => char - '0'))
end parseLabels

private def validateLabels(filename: String, labels: Seq[Int]): Either[AocError, Seq[Int]] =
  if labels.length < 4 then
    Left(AocError.ParseError(filename, "expected at least four cups to play a move"))
  else if labels.distinct.length != labels.length then
    Left(AocError.ParseError(filename, "cup labels must be distinct"))
  else if labels.sorted != (1 to labels.length).toSeq then
    Left(AocError.ParseError(filename, s"expected cup labels 1-${labels.length}"))
  else Right(labels)
end validateLabels
