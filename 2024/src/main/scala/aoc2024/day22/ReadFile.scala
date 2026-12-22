package aoc2024.day22

import aoc2024.util.AocError
import aoc2024.util.readResource
import zio.*

/** Load and validate the Day22 buyer secret numbers for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Seq[Secret]] = readResource(filename)(parse)
