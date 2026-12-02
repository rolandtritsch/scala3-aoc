package aoc2018.day01

import aoc2018.util.AocError

opaque type Change = Int

def parseChange(filename: String, line: String, lineNumber: Int = 1): Either[AocError, Change] =
  line.trim.toIntOption.toRight(
    AocError
      .ParseError(filename, s"line $lineNumber: expected a signed integer frequency change: $line")
  )

private[day01] def changeValue(change: Change): Int = change
