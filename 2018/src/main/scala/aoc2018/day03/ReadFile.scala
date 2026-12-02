package aoc2018.day03

import aoc2018.util.AocError
import aoc2018.util.readResource
import zio.*

/** Load and validate Day03 input for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Seq[Claim]] = readResource(filename)(parse)
