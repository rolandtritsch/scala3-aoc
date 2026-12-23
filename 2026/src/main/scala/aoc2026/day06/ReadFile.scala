package aoc2026.day06

import aoc2026.util.AocError
import aoc2026.util.readResource
import zio.*

/** Load and validate the Day06 wiring manual. */
def readFile(filename: String): ZIO[Any, AocError, Wiring] = readResource(filename)(parse)
