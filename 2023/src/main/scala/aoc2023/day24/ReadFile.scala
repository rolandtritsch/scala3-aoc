package aoc2023.day24

import aoc2023.util.AocError
import aoc2023.util.readResource
import zio.*

/** Load and validate the Day24 hailstone trajectories for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Seq[Hailstone]] = readResource(filename)(parse)
