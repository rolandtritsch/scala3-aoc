package aoc2024.day25

import aoc2024.util.AocError
import aoc2024.util.readResource
import zio.*

/** Load and validate the Day25 lock/key schematics input. */
def readFile(filename: String): ZIO[Any, AocError, Schematics] = readResource(filename)(parse)
