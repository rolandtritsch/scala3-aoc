package aoc2024.day07

import aoc2024.util.AocError
import aoc2024.util.readResource
import zio.*

/** Load and validate the Day07 calibration equations input. */
def readFile(filename: String): ZIO[Any, AocError, Seq[CalibrationEquation]] =
  readResource(filename)(parse)
