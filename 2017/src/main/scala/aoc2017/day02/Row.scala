package aoc2017.day02

import aoc2017.util.AocError

final case class Row(values: Seq[Int])

object Row:

  def parse(line: String, lineNumber: Int): Either[AocError, Row] =
    val parts = line.trim.split("\\s+").filter(_.nonEmpty)
    if parts.isEmpty then
      Left(AocError.ParseError("Day02", s"line $lineNumber: expected at least one number"))
    else
      parts.toSeq.map(_.toIntOption).foldLeft[Either[AocError, Seq[Int]]](Right(Seq.empty)) {
        (acc, maybeInt) =>
          for
            seq <- acc
            value <- maybeInt.toRight(AocError.ParseError(
              "Day02",
              s"line $lineNumber: expected integer, got ${maybeInt.getOrElse("")}",
            ))
          yield seq :+ value
      }.map(Row.apply)
  end parse

end Row
