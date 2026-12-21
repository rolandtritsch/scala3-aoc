package aoc2023.day15

import aoc2023.util.AocError
import aoc2023.util.readResource
import zio.*

/** Load and validate the Day15 initialization sequence for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Seq[Step]] = readResource(filename)(parse)
