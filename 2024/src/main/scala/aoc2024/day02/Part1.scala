package aoc2024.day02

/** A report is safe when adjacent levels all change in the same direction by 1 to 3. */
def isSafe(report: Report): Boolean =
  val diffs = report.levels.zip(report.levels.drop(1)).map((left, right) => right - left)
  val gradual = diffs.forall(diff => diff.abs >= 1 && diff.abs <= 3)
  gradual && (diffs.forall(_ > 0) || diffs.forall(_ < 0))

/** Count the safe reports. */
def part1(reports: Seq[Report]): Int = reports.count(isSafe)
