package aoc2025.day07

import aoc2025.util.AocError
import aoc2025.util.readResource
import zio.*

/** Load and validate the Day07 tachyon manifold diagram. */
def readFile(filename: String): ZIO[Any, AocError, Manifold] = readResource(filename)(parse)
