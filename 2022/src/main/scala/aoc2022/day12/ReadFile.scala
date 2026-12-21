package aoc2022.day12

import aoc2022.util.AocError
import aoc2022.util.readResource
import zio.*

/** Load and validate the Day12 heightmap for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Heightmap] = readResource(filename)(parse)
