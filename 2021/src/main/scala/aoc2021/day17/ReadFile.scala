package aoc2021.day17

import aoc2021.util.AocError
import aoc2021.util.readResource
import zio.*

/** Load and validate the Day17 target area for both parts. */
def readFile(filename: String): ZIO[Any, AocError, TargetArea] = readResource(filename)(parse)
