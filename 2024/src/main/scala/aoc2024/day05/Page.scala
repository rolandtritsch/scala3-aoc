package aoc2024.day05

import aoc2024.util.AocError

/** A page number from the safety manual printer input. */
opaque type Page = Int

/** Expose the numeric value of a page number. */
def pageValue(page: Page): Int = page

/** Parse a non-negative page number, reporting the offending text. */
def parsePage(filename: String, lineNumber: Int, text: String): Either[AocError, Page] = text
  .toIntOption.filter(_ >= 0)
  .toRight(AocError.ParseError(filename, s"line $lineNumber: invalid page number '$text'"))
