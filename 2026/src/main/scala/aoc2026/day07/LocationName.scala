package aoc2026.day07

import aoc2026.util.AocError

/** A location's unique name, made only of capital letters. */
opaque type LocationName = String

private[day07] def locationName(value: String): LocationName = value

val shovelLocation: LocationName = locationName("SHOVEL")

/** The location of the giant X the barrel of quantum uncertainty was buried under. */
val xLocation: LocationName = locationName("X")

/** The location's name, giving the equation solver a stable pivot order. */
def locationNameText(location: LocationName): String = location

/** Parse a location name, rejecting any character outside A-Z. */
def parseLocationName(
    filename: String,
    lineNumber: Int,
    token: String,
): Either[AocError, LocationName] =
  if token.nonEmpty && token.forall(character => character.isUpper && character.isLetter) then
    Right(locationName(token))
  else Left(AocError.ParseError(filename, s"line $lineNumber: invalid location name '$token'"))
end parseLocationName
