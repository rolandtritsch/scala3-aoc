package aoc2020.day16

import aoc2020.util.AocError
import aoc2020.util.readResource
import zio.*

/** Load, parse, and validate Day16 ticket notes for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Input] = readResource(filename)(parse)
