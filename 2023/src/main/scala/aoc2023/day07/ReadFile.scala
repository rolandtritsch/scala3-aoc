package aoc2023.day07

import aoc2023.util.AocError
import aoc2023.util.readResource
import zio.*

/** Load and validate the Day07 Camel Cards hands for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Seq[HandBid]] = readResource(filename)(parse)
