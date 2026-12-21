package aoc2023.day08

import aoc2023.util.AocError
import aoc2023.util.readResource
import zio.*

/** Load and validate the Day08 wasteland map for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Wasteland] = readResource(filename)(parse)
