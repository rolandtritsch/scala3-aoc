package aoc2021.day15

import aoc2021.util.AocError
import aoc2021.util.readResource
import zio.*

/** Load and validate Day15 input for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Input] = readResource(filename)(parse)
