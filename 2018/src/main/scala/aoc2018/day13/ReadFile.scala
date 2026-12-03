package aoc2018.day13

import aoc2018.util.AocError
import aoc2018.util.readResource
import zio.*

/** Load and validate Day13 input for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Mine] = readResource(filename)(parse)
