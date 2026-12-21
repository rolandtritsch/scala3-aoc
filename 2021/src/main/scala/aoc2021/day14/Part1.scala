package aoc2021.day14

import aoc2021.util.AocError

private val insertionSteps = 10

/** Apply 10 steps of pair insertion and subtract the least frequent element count from the most. */
def part1(input: Input): Either[AocError, Long] =
  polymerAfter(input.template, input.rules, insertionSteps).flatMap(elementCountSpread)

private def polymerAfter(
    template: Seq[Element],
    rules: Map[Pair, Element],
    steps: Int,
): Either[AocError, Vector[Element]] = (1 to steps)
  .foldLeft[Either[AocError, Vector[Element]]](Right(Vector.from(template))) { case (result, _) =>
    result.flatMap(insertOnce(_, rules))
  }
end polymerAfter

/** Build the next polymer simultaneously from every adjacent pair in the current polymer. */
private def insertOnce(
    polymer: Seq[Element],
    rules: Map[Pair, Element],
): Either[AocError, Vector[Element]] =
  // Vector keeps repeated appends amortized constant time while the polymer roughly doubles per step.
  polymer.zip(polymer.drop(1)).foldLeft[Either[AocError, Vector[Element]]](Right(Vector.empty)) {
    case (result, (left, right)) =>
      for
        built <- result
        inserted <- rules.get(Pair(left, right)).toRight(missingRule(left, right))
      yield built :+ left :+ inserted
  }.map(built => polymer.lastOption.fold(built)(last => built :+ last))
end insertOnce

private def missingRule(left: Element, right: Element): AocError = AocError
  .ValidationError(s"no insertion rule for pair '${elementValue(left)}${elementValue(right)}'")

private def elementCountSpread(polymer: Seq[Element]): Either[AocError, Long] =
  val counts = polymer.groupMapReduce((element: Element) => element)(_ => 1L)(_ + _).values.toSeq
  if counts.isEmpty then Left(AocError.ValidationError("polymer is empty"))
  else Right(counts.max - counts.min)
