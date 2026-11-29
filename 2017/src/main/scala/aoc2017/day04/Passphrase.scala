package aoc2017.day04

import aoc2017.util.AocError

final case class Passphrase(words: Seq[String])

object Passphrase:

  def parse(line: String, lineNumber: Int): Either[AocError, Passphrase] =
    val words = line.trim.split("\\s+").filter(_.nonEmpty)
    if words.isEmpty then
      Left(AocError.ParseError("Day04", s"line $lineNumber: expected at least one word"))
    else Right(Passphrase(words.toSeq))

end Passphrase
