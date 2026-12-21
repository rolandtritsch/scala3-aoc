package aoc2023.day12

import aoc2023.util.AocError
import aoc2023.util.readResource
import zio.*

/** Load and validate the Day12 condition records for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Seq[ConditionRecord]] =
  readResource(filename)(parse)
