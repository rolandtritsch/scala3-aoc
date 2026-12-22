package aoc2025.day01

import aoc2025.util.AocError
import aoc2025.util.readResource
import zio.*

/** Load and validate the Day01 rotation input. */
def readFile(filename: String): ZIO[Any, AocError, Seq[Rotation]] = readResource(filename)(parse)
