package aoc2023.day01

/** Sum of every line's two-digit calibration value using only decimal numerals. */
def part1(lines: Seq[CalibrationLine]): Option[Long] = lines.foldLeft(Option(0L)) { (total, line) =>
  for
    sum <- total
    calibration <- calibrationFrom(numeralOccurrences(line))
  yield sum + calibrationValue(calibration)
}
end part1

/** A line's decimal-numeral digits, ignoring spelled-out digits. */
private def numeralOccurrences(line: CalibrationLine): Seq[DigitOccurrence] = line.occurrences
  .filter(_.form == DigitForm.Numeral)
