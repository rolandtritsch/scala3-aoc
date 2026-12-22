package aoc2024.day08

import aoc2024.util.AocError
import aoc2024.util.readResource
import zio.*

/** Load and validate the Day08 antenna map input. */
def readFile(filename: String): ZIO[Any, AocError, AntennaMap] = readResource(filename)(parse)
