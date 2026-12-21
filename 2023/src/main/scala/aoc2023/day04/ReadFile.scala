package aoc2023.day04

import aoc2023.util.AocError
import aoc2023.util.readResource
import zio.*

/** Load and validate the Day04 scratchcards for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Seq[Card]] = readResource(filename)(parse)
