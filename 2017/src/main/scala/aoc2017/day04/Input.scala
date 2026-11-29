package aoc2017.day04

import aoc2017.util.AocError

final case class Input(passphrases: Seq[Passphrase])

def parse(filename: String, input: String): Either[AocError, Input] =
  val lines = input.linesIterator.zipWithIndex.toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one passphrase"))
  else
    lines.foldLeft[Either[AocError, Seq[Passphrase]]](Right(Seq.empty)) {
      case (acc, (line, index)) =>
        for
          passphrases <- acc
          passphrase <- Passphrase.parse(line, index + 1)
        yield passphrases :+ passphrase
    }.map(Input.apply)
end parse
