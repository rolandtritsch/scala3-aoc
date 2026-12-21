package aoc2023.day06

import aoc2023.util.AocError
import aoc2023.util.readResource
import zio.*

/** Load and validate the Day06 boat races for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Seq[Race]] = readResource(filename)(parse)
