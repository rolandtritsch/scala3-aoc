package aoc2023.day03

import aoc2023.util.AocError
import aoc2023.util.readResource
import zio.*

/** Load and validate the Day03 engine schematic for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Schematic] = readResource(filename)(parse)
