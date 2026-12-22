package aoc2025.day12

import aoc2025.util.AocError
import aoc2025.util.readResource
import zio.*

/** Load and validate the Day12 present shapes and regions. */
def readFile(filename: String): ZIO[Any, AocError, Farm] = readResource(filename)(parse)
