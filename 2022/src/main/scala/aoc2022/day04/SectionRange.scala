package aoc2022.day04

import aoc2022.util.AocError

/** A section ID in the camp's numbering. */
opaque type SectionId = Int

private[day04] def sectionId(value: Int): SectionId = value
private[day04] def sectionIdValue(id: SectionId): Int = id

/** An inclusive range of section IDs assigned to one Elf. */
final case class SectionRange(first: SectionId, last: SectionId)
end SectionRange

/** Parse an inclusive `a-b` range, rejecting malformed tokens or inverted bounds. */
private[day04] def parseRange(
    filename: String,
    lineNumber: Int,
    token: String,
): Either[AocError, SectionRange] = token.split("-", -1).toSeq match
  case Seq(rawFirst, rawLast) =>
    for
      first <- parseSectionId(filename, lineNumber, token, rawFirst)
      last <- parseSectionId(filename, lineNumber, token, rawLast)
      range <-
        if sectionIdValue(first) <= sectionIdValue(last) then Right(SectionRange(first, last))
        else
          Left(
            AocError.ParseError(filename, s"line $lineNumber: range starts after it ends: '$token'")
          )
    yield range
  case _ => Left(
      AocError.ParseError(filename, s"line $lineNumber: expected a section range 'a-b': '$token'")
    )
end parseRange

private def parseSectionId(
    filename: String,
    lineNumber: Int,
    token: String,
    raw: String,
): Either[AocError, SectionId] =
  if raw.nonEmpty && raw.forall(_.isDigit) then
    raw.toIntOption.map(sectionId)
      .toRight(AocError.ParseError(filename, s"line $lineNumber: invalid section ID in '$token'"))
  else Left(AocError.ParseError(filename, s"line $lineNumber: invalid section ID in '$token'"))
end parseSectionId

/** True when `outer` includes every section ID that `inner` includes. */
private[day04] def rangeContains(outer: SectionRange, inner: SectionRange): Boolean =
  sectionIdValue(outer.first) <= sectionIdValue(inner.first) &&
    sectionIdValue(inner.last) <= sectionIdValue(outer.last)
