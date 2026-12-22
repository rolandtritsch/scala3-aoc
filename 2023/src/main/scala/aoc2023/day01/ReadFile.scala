package aoc2023.day01

import aoc2023.util.AocError
import aoc2023.util.readResource
import zio.*

/** Load and validate the Day01 calibration document for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Seq[CalibrationLine]] =
  readResource(filename)(parse)
