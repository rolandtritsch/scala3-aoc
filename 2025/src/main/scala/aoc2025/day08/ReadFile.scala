package aoc2025.day08

import aoc2025.util.AocError
import aoc2025.util.readResource
import zio.*

/** Load and validate the Day08 junction box positions. */
def readFile(filename: String): ZIO[Any, AocError, Playground] = readResource(filename)(parse)
