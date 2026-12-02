package aoc2018.day18

import aoc2018.util.AocError
import aoc2018.util.readResource
import zio.*

/** Load and validate Day18 input for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Area] = readResource(filename)(parse)
