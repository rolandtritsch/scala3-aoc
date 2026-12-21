package aoc2023.day05

import aoc2023.util.AocError
import aoc2023.util.readResource
import zio.*

/** Load and validate the Day05 almanac for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Almanac] = readResource(filename)(parse)
