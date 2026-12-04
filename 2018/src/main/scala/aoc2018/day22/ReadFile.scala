package aoc2018.day22

import aoc2018.util.AocError
import aoc2018.util.readResource
import zio.*

/** Load and validate Day22 input for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Scan] = readResource(filename)(parse)
