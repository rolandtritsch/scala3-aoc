package aoc2024.day14

import aoc2024.util.AocError
import aoc2024.util.readResource
import zio.*

/** Load and validate the Day14 robot configuration input. */
def readFile(filename: String): ZIO[Any, AocError, Robots] = readResource(filename)(parse)
