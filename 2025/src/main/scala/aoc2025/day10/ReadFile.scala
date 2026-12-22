package aoc2025.day10

import aoc2025.util.AocError
import aoc2025.util.readResource
import zio.*

/** Load and validate the Day10 factory machines. */
def readFile(filename: String): ZIO[Any, AocError, Factory] = readResource(filename)(parse)
