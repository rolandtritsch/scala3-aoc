package aoc2024.day24

import aoc2024.util.AocError
import aoc2024.util.readResource
import zio.*

/** Load and validate the Day24 device for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Circuit] = readResource(filename)(parse)
