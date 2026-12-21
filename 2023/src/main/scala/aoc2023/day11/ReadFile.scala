package aoc2023.day11

import aoc2023.util.AocError
import aoc2023.util.readResource
import zio.*

/** Load and validate the Day11 cosmic image for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Universe] = readResource(filename)(parse)
