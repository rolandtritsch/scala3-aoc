package aoc2017.day17

import aoc2017.util.AocError
import aoc2017.util.readResource
import zio.*

/** Load and validate Day17 input. */
def readFile(filename: String): ZIO[Any, AocError, Input] = readResource(filename)(parse)
