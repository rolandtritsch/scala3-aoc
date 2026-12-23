package aoc2026.day09

import aoc2026.util.AocError
import aoc2026.util.readResource
import zio.*

/** Load and validate the Day09 mainboard sketch. */
def readFile(filename: String): ZIO[Any, AocError, Board] = readResource(filename)(parse)
