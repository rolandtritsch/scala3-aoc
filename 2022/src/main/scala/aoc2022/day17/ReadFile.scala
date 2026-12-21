package aoc2022.day17

import aoc2022.util.AocError
import aoc2022.util.readResource
import zio.*

/** Load and validate the Day17 jet pattern. */
def readFile(filename: String): ZIO[Any, AocError, Input] = readResource(filename)(parse)
