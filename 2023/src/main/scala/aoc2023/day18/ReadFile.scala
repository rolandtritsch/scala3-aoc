package aoc2023.day18

import aoc2023.util.AocError
import aoc2023.util.readResource
import zio.*

/** Load and validate the Day18 dig plan for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Seq[Step]] = readResource(filename)(parse)
