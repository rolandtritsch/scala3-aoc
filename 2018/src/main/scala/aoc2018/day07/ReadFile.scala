package aoc2018.day07

import aoc2018.util.AocError
import aoc2018.util.readResource
import zio.*

/** Load and validate Day07 input for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Seq[Dependency]] = readResource(filename)(parse)
