package aoc2023.day12

/** Expand a record into five copies joined by unknown springs, as part 2 specifies. */
private def unfold(record: ConditionRecord, copies: Int): ConditionRecord = ConditionRecord(
  Seq.fill(copies)(record.springs)
    .reduceLeft((all, next) => all ++ Seq(SpringState.Unknown) ++ next),
  Seq.fill(copies)(record.damagedGroups).flatten,
)

/** Total arrangements across every five-fold unfolded condition record. */
def part2(records: Seq[ConditionRecord]): Long = records
  .map(record => countArrangements(unfold(record, 5))).sum
