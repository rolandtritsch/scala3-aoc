package aoc2023.day01

/** Sum of every line's two-digit calibration value. */
def part1(calibrations: Seq[Calibration]): Long = calibrations
  .foldLeft(0L)((total, calibration) => total + calibrationValue(calibration))
