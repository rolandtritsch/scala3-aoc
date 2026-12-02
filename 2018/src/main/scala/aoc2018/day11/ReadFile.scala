package aoc2018.day11

import aoc2018.util.AocError
import aoc2018.util.readResource
import zio.*

/** Load and validate Day11 input for both parts. */
def readFile(filename: String): ZIO[Any, AocError, SerialNumber] = readResource(filename)(parse)
