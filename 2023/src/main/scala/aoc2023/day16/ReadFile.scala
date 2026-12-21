package aoc2023.day16

import aoc2023.util.AocError
import aoc2023.util.readResource
import zio.*

/** Load and validate the Day16 contraption for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Contraption] = readResource(filename)(parse)
