package aoc2018.day07

import aoc2018.util.AocError

/** A requirement that `before` must be completed before `after` may begin. */
final case class Dependency(before: Step, after: Step)

/** Parse the whole instruction list, preserving line order, and reject an empty list. */
def parse(filename: String, input: String): Either[AocError, Seq[Dependency]] = input.linesIterator
  .zipWithIndex
  .foldLeft[Either[AocError, Seq[Dependency]]](Right(Seq.empty)) { case (result, (line, index)) =>
    for
      dependencies <- result
      dependency <- parseDependency(filename, line, index + 1)
    yield dependency +: dependencies
  }.flatMap { reversed =>
    if reversed.isEmpty then
      Left(AocError.ParseError(filename, "expected at least one step dependency"))
    else Right(reversed.reverse)
  }
end parse

private val dependencyPattern =
  """^Step ([A-Z]) must be finished before step ([A-Z]) can begin\.$""".r

/** Parse one `Step X must be finished before step Y can begin.` line into a [[Dependency]]. */
def parseDependency(filename: String, line: String, lineNumber: Int): Either[AocError, Dependency] =
  line match
    case dependencyPattern(beforeRaw, afterRaw) =>
      for
        before <- parseStep(filename, beforeRaw, lineNumber)
        after <- parseStep(filename, afterRaw, lineNumber)
      yield Dependency(before, after)
    case _ => Left(AocError.ParseError(
        filename,
        s"line $lineNumber: expected 'Step X must be finished before step Y can begin.': $line",
      ))
end parseDependency
