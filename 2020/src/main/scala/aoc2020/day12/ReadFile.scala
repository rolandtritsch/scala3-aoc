package aoc2020.day12

import aoc2020.util.AocError
import aoc2020.util.readResource
import zio.*

/** Load, parse, and validate Day12 navigation instructions for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Input] = readResource(filename)(parse)
