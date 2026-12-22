package aoc2025.day06

import aoc2025.util.AocError
import aoc2025.util.readResource
import zio.*

/** Load and validate the Day06 cephalopod worksheet. */
def readFile(filename: String): ZIO[Any, AocError, Worksheet] = readResource(filename)(parse)
