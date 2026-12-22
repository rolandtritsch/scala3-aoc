package aoc2023.day01

/** Sum of every line's two-digit calibration value counting spelled-out digits too. */
def part2(lines: Seq[CalibrationLine]): Option[Long] = lines.foldLeft(Option(0L)) { (total, line) =>
  for
    sum <- total
    calibration <- calibrationFrom(line.occurrences)
  yield sum + calibrationValue(calibration)
}
end part2
