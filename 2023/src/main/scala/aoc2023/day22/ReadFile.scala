package aoc2023.day22

import aoc2023.util.AocError
import aoc2023.util.readResource
import zio.*

/** Load and validate the Day22 brick snapshot for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Seq[Brick]] = readResource(filename)(parse)
