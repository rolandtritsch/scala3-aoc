package aoc2024.day10

import aoc2024.util.AocError
import aoc2024.util.readResource
import zio.*

/** Load and validate the Day10 topographic map input. */
def readFile(filename: String): ZIO[Any, AocError, TopographicMap] = readResource(filename)(parse)
