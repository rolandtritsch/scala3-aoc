package aoc2025.day09

import aoc2025.util.AocError
import aoc2025.util.readResource
import zio.*

/** Load and validate the Day09 red tile positions. */
def readFile(filename: String): ZIO[Any, AocError, Floor] = readResource(filename)(parse)
