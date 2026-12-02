package aoc2018.day06

import aoc2018.util.AocError
import aoc2018.util.readResource
import zio.*

/** Load and validate Day06 input for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Seq[Point]] = readResource(filename)(parse)
