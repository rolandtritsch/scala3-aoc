package aoc2021.day24

import aoc2021.util.AocError
import aoc2021.util.readResource
import zio.*

/** Load and validate Day24 input for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Program] = readResource(filename)(parse)
