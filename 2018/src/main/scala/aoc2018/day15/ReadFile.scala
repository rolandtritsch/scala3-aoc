package aoc2018.day15

import aoc2018.util.AocError
import aoc2018.util.readResource
import zio.*

/** Load and validate Day15 input for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Cave] = readResource(filename)(parse)
