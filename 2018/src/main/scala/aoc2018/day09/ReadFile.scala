package aoc2018.day09

import aoc2018.util.AocError
import aoc2018.util.readResource
import zio.*

/** Load and validate Day09 input for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Game] = readResource(filename)(parse)
