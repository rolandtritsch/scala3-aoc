package aoc2026.day01

/** How many container IDs each puzzle part asks about. */
private val wantedIds: Int = 3

/** Each distinct container ID in the list paired with how many times it appears. */
private def idCounts(ids: Seq[ContainerId]): Seq[(ContainerId, Int)] = ids.groupBy(identity).toSeq
  .map((id, occurrences) => (id, occurrences.size))

/** The most common IDs, smaller ID first on ties so the result is stable. */
private[day01] def mostCommonIds(ids: Seq[ContainerId]): Seq[ContainerId] = idCounts(ids)
  .sortBy((id, count) => (-count, containerIdValue(id))).take(wantedIds).map(_._1)

/** The least common IDs, smaller ID first on ties so the result is stable. */
private[day01] def leastCommonIds(ids: Seq[ContainerId]): Seq[ContainerId] = idCounts(ids)
  .sortBy((id, count) => (count, containerIdValue(id))).take(wantedIds).map(_._1)
