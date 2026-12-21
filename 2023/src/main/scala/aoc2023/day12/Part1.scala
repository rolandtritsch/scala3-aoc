package aoc2023.day12

/** Total number of spring arrangements matching every record's damaged groups. */
def part1(records: Seq[ConditionRecord]): Long = records.map(countArrangements).sum
