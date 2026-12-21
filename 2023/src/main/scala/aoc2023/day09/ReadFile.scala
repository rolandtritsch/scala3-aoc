package aoc2023.day09

import aoc2023.util.AocError
import aoc2023.util.readResource
import zio.*

/** Load and validate the Day09 OASIS report for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Seq[History]] = readResource(filename)(parse)
