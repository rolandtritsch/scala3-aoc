package aoc2025.day11

import aoc2025.util.AocError
import aoc2025.util.readResource
import zio.*

/** Load and validate the Day11 reactor wiring diagram. */
def readFile(filename: String): ZIO[Any, AocError, Wiring] = readResource(filename)(parse)
