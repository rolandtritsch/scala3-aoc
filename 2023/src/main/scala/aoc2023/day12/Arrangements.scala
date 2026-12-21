package aoc2023.day12

/** Number of assignments of unknown springs matching the record's damaged groups. */
def countArrangements(record: ConditionRecord): Long =
  val pattern = record.springs.toIndexedSeq
  val groups = record.damagedGroups.toIndexedSeq
  val length = pattern.length
  val groupCount = groups.length
  val operationalPrefix = pattern
    .scanLeft(0)((count, state) => count + (if state == SpringState.Operational then 1 else 0))
  val terminalRow = IndexedSeq
    .tabulate(groupCount + 1)(groupIndex => if groupIndex == groupCount then 1L else 0L)
  // Row for a position holds, per group index, the arrangements of the pattern suffix that place
  // exactly the groups from that index on. The row for `position` sits at `rows(length - position)`.
  val rows = (length - 1 to 0 by -1).foldLeft(Vector(terminalRow)) { (computed, position) =>
    val nextRow = computed(length - position - 1)
    val row = (0 to groupCount).map { groupIndex =>
      val operationalOption =
        if pattern(position) == SpringState.Damaged then 0L else nextRow(groupIndex)
      operationalOption +
        placeGroup(pattern, groups, operationalPrefix, computed, position, groupIndex)
    }.toIndexedSeq
    computed :+ row
  }
  rows.lastOption.flatMap(_.headOption).getOrElse(0L)
end countArrangements

/** Ways to place one damaged group at `position`, forcing the following spring operational. */
private def placeGroup(
    pattern: IndexedSeq[SpringState],
    groups: IndexedSeq[Int],
    operationalPrefix: IndexedSeq[Int],
    computed: Vector[IndexedSeq[Long]],
    position: Int,
    groupIndex: Int,
): Long =
  if groupIndex == groups.length then 0L
  else
    val length = pattern.length
    val groupEnd = position + groups(groupIndex)
    val spanIsFree = groupEnd <= length &&
      operationalPrefix(groupEnd) - operationalPrefix(position) == 0
    val separatorIsFree = groupEnd >= length || pattern(groupEnd) != SpringState.Damaged
    if !spanIsFree || !separatorIsFree then 0L
    else
      // The separator spring after the group is consumed as operational, or the row ends here.
      val nextPosition = math.min(groupEnd + 1, length)
      computed(length - nextPosition)(groupIndex + 1)
end placeGroup
