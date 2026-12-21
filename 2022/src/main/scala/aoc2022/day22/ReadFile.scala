package aoc2022.day22

import aoc2022.util.AocError
import aoc2022.util.readResource
import zio.*

/** Load and validate the Day22 board and path for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Input] = readResource(filename)(parse)
