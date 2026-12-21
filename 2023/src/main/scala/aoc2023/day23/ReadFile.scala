package aoc2023.day23

import aoc2023.util.AocError
import aoc2023.util.readResource
import zio.*

/** Load and validate the Day23 hiking map for both parts. */
def readFile(filename: String): ZIO[Any, AocError, TrailMap] = readResource(filename)(parse)
