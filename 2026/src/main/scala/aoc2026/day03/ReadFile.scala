package aoc2026.day03

import aoc2026.util.AocError
import aoc2026.util.readResource
import zio.*

/** Load and validate the Day03 forest map. */
def readFile(filename: String): ZIO[Any, AocError, Forest] = readResource(filename)(parse)
