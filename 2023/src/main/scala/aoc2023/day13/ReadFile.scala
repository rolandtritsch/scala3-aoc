package aoc2023.day13

import aoc2023.util.AocError
import aoc2023.util.readResource
import zio.*

/** Load and validate the Day13 mirror patterns for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Seq[Pattern]] = readResource(filename)(parse)
