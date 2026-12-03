package aoc2018.day23

import aoc2018.util.AocError
import aoc2018.util.readResource
import zio.*

/** Load and validate Day23 input for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Seq[Nanobot]] = readResource(filename)(parse)
