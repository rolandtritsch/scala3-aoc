package aoc2025.day02

import aoc2025.util.AocError
import aoc2025.util.readResource
import zio.*

/** Load and validate the Day02 gift-shop product ID ranges. */
def readFile(filename: String): ZIO[Any, AocError, Seq[IdRange]] = readResource(filename)(parse)
