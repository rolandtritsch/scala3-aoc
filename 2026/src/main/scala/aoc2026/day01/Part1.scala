package aoc2026.day01

/** How many of the most common container IDs the puzzle asks for. */
private val wantedIds: Int = 3

/** Multiply together the three container IDs that appear most often in the list. */
def part1(ids: Seq[ContainerId]): Long = mostCommon(ids, wantedIds).map(containerIdValue)
  .map(_.toLong).product

/** The `wanted` most common IDs, breaking ties by the smaller ID first so the result is stable. */
private def mostCommon(ids: Seq[ContainerId], wanted: Int): Seq[ContainerId] = ids.groupBy(identity)
  .toSeq.map((id, occurrences) => (id, occurrences.size))
  .sortBy((id, count) => (-count, containerIdValue(id))).take(wanted).map(_._1)
