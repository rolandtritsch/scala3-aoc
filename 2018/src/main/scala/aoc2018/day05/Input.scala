package aoc2018.day05

import aoc2018.util.AocError

/** A scanned polymer: the ordered units that make up the chain. */
final case class Input(units: Seq[PolymerUnit])

/** Parse the polymer's single line into an ordered sequence of units. */
def parse(filename: String, input: String): Either[AocError, Input] =
  val polymer = input.stripSuffix("\n")
  if polymer.isEmpty then Left(AocError.ParseError(filename, "expected a non-empty polymer"))
  else
    polymer.zipWithIndex.foldLeft[Either[AocError, Seq[PolymerUnit]]](Right(Seq.empty)) {
      case (acc, (c, index)) =>
        for
          units <- acc
          unit <- parseUnit(filename, c, index + 1)
        yield unit +: units
    }.map(units => Input(units.reverse))
end parse
