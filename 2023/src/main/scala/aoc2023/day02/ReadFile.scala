package aoc2023.day02

import aoc2023.util.AocError
import aoc2023.util.readResource
import zio.*

/** Load and validate the Day02 cube games for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Seq[Game]] = readResource(filename)(parse)
