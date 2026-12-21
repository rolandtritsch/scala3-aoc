package aoc2021.day18

import aoc2021.util.AocError
import aoc2021.util.readResource
import zio.*

/** Load and validate Day18 input for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Seq[SnailfishNumber]] =
  readResource(filename)(parse)
