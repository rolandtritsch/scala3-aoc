package aoc2023.day17

import aoc2023.util.AocError
import aoc2023.util.readResource
import zio.*

/** Load and validate the Day17 heat-loss map for both parts. */
def readFile(filename: String): ZIO[Any, AocError, HeatMap] = readResource(filename)(parse)
