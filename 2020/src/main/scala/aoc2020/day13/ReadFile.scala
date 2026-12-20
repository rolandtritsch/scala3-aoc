package aoc2020.day13

import aoc2020.util.AocError
import aoc2020.util.readResource
import zio.*

/** Load, parse, and validate the Day13 shuttle notes for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Input] = readResource(filename)(parse)
