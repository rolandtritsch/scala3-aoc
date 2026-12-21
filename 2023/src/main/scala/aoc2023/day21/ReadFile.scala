package aoc2023.day21

import aoc2023.util.AocError
import aoc2023.util.readResource
import zio.*

/** Load and validate the Day21 garden map for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Garden] = readResource(filename)(parse)
