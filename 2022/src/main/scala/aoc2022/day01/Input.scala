package aoc2022.day01

import aoc2022.util.AocError

/** The validated list of Elves, one per blank-line-separated group. */
final case class Input(elves: Seq[Elf])
end Input

/** Parse blank-line-separated groups of calorie counts. */
def parse(filename: String, input: String): Either[AocError, Input] =
  val lines = input.linesIterator.toSeq
  val folded = lines.zipWithIndex
    .foldLeft[Either[AocError, (Seq[Elf], Seq[Calorie])]](Right((Seq.empty, Seq.empty))) {
      case (acc, (rawLine, index)) =>
        val line = rawLine.trim
        acc.flatMap { (elves, current) =>
          if line.isEmpty then flushGroup(filename, index + 1, elves, current)
          else parseCalorie(filename, index + 1, line).map(calorie => (elves, current :+ calorie))
        }
    }
  folded.flatMap { (elves, current) =>
    val finished = if current.isEmpty then elves else elves :+ Elf(current)
    if finished.isEmpty then Left(AocError.ParseError(filename, "expected at least one Elf"))
    else Right(Input(finished))
  }
end parse

private def flushGroup(
    filename: String,
    lineNumber: Int,
    elves: Seq[Elf],
    current: Seq[Calorie],
): Either[AocError, (Seq[Elf], Seq[Calorie])] =
  if current.isEmpty then
    Left(AocError.ParseError(filename, s"line $lineNumber: unexpected blank line"))
  else Right((elves :+ Elf(current), Seq.empty))
end flushGroup
