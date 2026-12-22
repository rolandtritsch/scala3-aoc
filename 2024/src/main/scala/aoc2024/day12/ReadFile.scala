package aoc2024.day12

import aoc2024.util.AocError
import aoc2024.util.readResource
import zio.*

/** Load and validate the Day12 garden map input. */
def readFile(filename: String): ZIO[Any, AocError, GardenMap] = readResource(filename)(parse)
