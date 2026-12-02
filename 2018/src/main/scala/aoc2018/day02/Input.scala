package aoc2018.day02

import aoc2018.util.AocError

/** A box ID: a non-empty sequence of lowercase letters scanned from a warehouse box. */
opaque type BoxId = String

object BoxId:

  def parse(filename: String, line: String, lineNumber: Int): Either[AocError, BoxId] =
    if line.nonEmpty && line.forall(_.isLower) then Right(line)
    else
      Left(AocError.ParseError(filename, s"line $lineNumber: expected a lowercase box ID: $line"))

  extension (id: BoxId) def value: String = id

/** The list of box IDs scanned from every warehouse box. */
final case class Input(ids: Seq[BoxId])

def parse(filename: String, input: String): Either[AocError, Input] =
  val lines = input.linesIterator.zipWithIndex.toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one box ID"))
  else
    lines.foldLeft[Either[AocError, Seq[BoxId]]](Right(Seq.empty)) { case (acc, (line, index)) =>
      for
        ids <- acc
        boxId <- BoxId.parse(filename, line, index + 1)
      yield ids :+ boxId
    }.map(Input.apply)
end parse
