package aoc2023.day01

/** The first and last decimal digits of one calibration line. */
case class Calibration(first: Digit, last: Digit)
end Calibration

/** Decode the two-digit calibration value described by the line's outer digits. */
def calibrationValue(calibration: Calibration): Int = calibration.first.value * 10 +
  calibration.last.value

/** The first and last occurrences' digits form a line's calibration value. */
def calibrationFrom(occurrences: Seq[DigitOccurrence]): Option[Calibration] =
  for
    first <- occurrences.headOption
    last <- occurrences.lastOption
  yield Calibration(first.digit, last.digit)
