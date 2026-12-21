package aoc2022.day24

import aoc2022.util.AocError
import aoc2022.util.readResource
import zio.*

/** Load and validate the Day24 valley map for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Valley] = readResource(filename)(parse)
