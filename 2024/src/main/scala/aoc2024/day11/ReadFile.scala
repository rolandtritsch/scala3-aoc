package aoc2024.day11

import aoc2024.util.AocError
import aoc2024.util.readResource
import zio.*

/** Load and validate the Day11 stone arrangement input. */
def readFile(filename: String): ZIO[Any, AocError, Stones] = readResource(filename)(parse)
