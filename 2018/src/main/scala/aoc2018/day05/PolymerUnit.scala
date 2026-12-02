package aoc2018.day05

import aoc2018.util.AocError

/** A single polymer unit: an element kind paired with its polarity. */
final case class PolymerUnit(kind: Char, polarity: Polarity)

/** Parse one character into a polymer unit; only letters form valid units. */
def parseUnit(filename: String, c: Char, position: Int): Either[AocError, PolymerUnit] =
  if c.isUpper then Right(PolymerUnit(c.toLower, Polarity.Upper))
  else if c.isLower then Right(PolymerUnit(c.toLower, Polarity.Lower))
  else Left(AocError.ParseError(filename, s"position $position: expected a letter unit: $c"))

/** True when two units share a kind with opposite polarity and thus react away. */
def reactsWith(a: PolymerUnit, b: PolymerUnit): Boolean = a.kind == b.kind &&
  a.polarity != b.polarity
