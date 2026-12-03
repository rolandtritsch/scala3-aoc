package aoc2018.day20

import aoc2018.util.AocError
import aoc2018.util.readResource
import zio.*

/** Load and validate Day 20 input for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Seq[Regex]] = readResource(filename)(parse)
