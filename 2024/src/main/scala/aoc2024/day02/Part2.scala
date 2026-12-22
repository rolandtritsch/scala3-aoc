package aoc2024.day02

/** Whether the Problem Dampener makes a report safe by dropping one level. */
private def isSafeWithDampener(report: Report): Boolean = isSafe(report) ||
  report.levels.indices.exists(index => isSafe(Report(report.levels.patch(index, Nil, 1))))

/** Count the safe reports when one bad level may be removed. */
def part2(reports: Seq[Report]): Int = reports.count(isSafeWithDampener)
