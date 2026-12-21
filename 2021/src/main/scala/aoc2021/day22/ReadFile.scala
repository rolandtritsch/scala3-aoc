package aoc2021.day22

import aoc2021.util.AocError
import aoc2021.util.readResource
import zio.*

/** Load and validate Day22 input for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Input] = readResource(filename)(parse)
