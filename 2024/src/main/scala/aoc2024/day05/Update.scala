package aoc2024.day05

/** A validated page update: the page numbers to print, in order. */
final case class Update(pages: Seq[Page])

/** The middle page of an update.
  *
  * A validated update always has an odd, non-zero page count, so its midpoint exists.
  */
def middlePage(update: Update): Page = update.pages(update.pages.length / 2)
