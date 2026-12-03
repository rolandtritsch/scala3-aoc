package aoc2018.day21

import aoc2018.util.AocError
import aoc2018.util.readResource
import zio.*

/** Load and validate Day 21 input for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Program] = readResource(filename)(parse)
