package aoc2024.day02

import aoc2024.util.AocError
import aoc2024.util.readResource
import zio.*

/** Load and validate the Day02 reactor reports input. */
def readFile(filename: String): ZIO[Any, AocError, Seq[Report]] = readResource(filename)(parse)
