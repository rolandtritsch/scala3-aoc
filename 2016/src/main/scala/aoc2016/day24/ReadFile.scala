package aoc2016.day24

import aoc2016.util.AocError
import aoc2016.util.readResource
import zio.*

/** Load and validate the Day24 air-duct layout. */
def readFile(filename: String): ZIO[Any, AocError, Input] = readResource(filename)(parse)
