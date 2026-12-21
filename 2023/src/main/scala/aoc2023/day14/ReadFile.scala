package aoc2023.day14

import aoc2023.util.AocError
import aoc2023.util.readResource
import zio.*

/** Load and validate the Day14 platform for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Platform] = readResource(filename)(parse)
