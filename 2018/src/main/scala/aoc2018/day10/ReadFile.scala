package aoc2018.day10

import aoc2018.util.AocError
import aoc2018.util.readResource
import zio.*

/** Load and validate Day10 input for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Seq[Star]] = readResource(filename)(parse)
