package aoc2024.day20

import aoc2024.util.AocError
import aoc2024.util.readResource
import zio.*

/** Load and validate the Day20 racetrack map for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Racetrack] = readResource(filename)(parse)
