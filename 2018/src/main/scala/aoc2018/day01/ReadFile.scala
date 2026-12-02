package aoc2018.day01

import aoc2018.util.AocError
import aoc2018.util.readResource
import zio.*

/** Load and validate Day01 input for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Input] = readResource(filename)(parse)
