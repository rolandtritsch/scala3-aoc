package aoc2022.day23

import aoc2022.util.AocError
import aoc2022.util.readResource
import zio.*

/** Load and validate the Day23 grove scan for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Seq[Position]] = readResource(filename)(parse)
