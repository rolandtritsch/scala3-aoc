package aoc2021.day14

import aoc2021.util.AocError

private val part2InsertionSteps = 40

/** Apply 40 steps of pair insertion and subtract the least frequent element count from the most. */
def part2(input: Input): Either[AocError, Long] =
  val pairCounts = countPairs(input.template)
  val elementCounts = countElements(input.template)
  applySteps(input.rules, pairCounts, elementCounts, part2InsertionSteps).flatMap(pairCountSpread)

/** Count how often each adjacent pair occurs in the starting template. */
private def countPairs(template: Seq[Element]): Map[Pair, Long] = template.zip(template.drop(1))
  .foldLeft(Map.empty[Pair, Long]) { case (counts, (left, right)) =>
    addCount(counts, Pair(left, right), 1L)
  }

/** Count each element once in the starting template. */
private def countElements(template: Seq[Element]): Map[Element, Long] = template
  .foldLeft(Map.empty[Element, Long])((counts, element) => addCount(counts, element, 1L))

private def addCount[K](counts: Map[K, Long], key: K, delta: Long): Map[K, Long] = counts
  .updated(key, counts.getOrElse(key, 0L) + delta)

/** Repeat the pair-count transition for the requested number of insertion steps. */
private def applySteps(
    rules: Map[Pair, Element],
    pairs: Map[Pair, Long],
    counts: Map[Element, Long],
    steps: Int,
): Either[AocError, Map[Element, Long]] = (1 to steps)
  .foldLeft[Either[AocError, (Map[Pair, Long], Map[Element, Long])]](Right((pairs, counts))) {
    case (acc, _) => acc.flatMap { case (currentPairs, currentCounts) =>
        step(rules, currentPairs, currentCounts)
      }
  }.map(_._2)
end applySteps

/** Expand every pair count into its two successor pairs and the inserted element's count. */
private def step(
    rules: Map[Pair, Element],
    pairs: Map[Pair, Long],
    counts: Map[Element, Long],
): Either[AocError, (Map[Pair, Long], Map[Element, Long])] = pairs
  .foldLeft[Either[AocError, (Map[Pair, Long], Map[Element, Long])]](Right((Map.empty, counts))) {
    case (acc, (pair, count)) =>
      for
        current <- acc
        inserted <- rules.get(pair).toRight(missingRule(pair.left, pair.right))
      yield
        val (nextPairs, nextCounts) = current
        val leftPair = Pair(pair.left, inserted)
        val rightPair = Pair(inserted, pair.right)
        (
          addCount(addCount(nextPairs, leftPair, count), rightPair, count),
          addCount(nextCounts, inserted, count),
        )
  }
end step

private def pairCountSpread(counts: Map[Element, Long]): Either[AocError, Long] =
  val values = counts.values.toSeq
  if values.isEmpty then Left(AocError.ValidationError("polymer is empty"))
  else Right(values.max - values.min)
