package aoc2026.day12

import aoc2026.util.AocError
import aoc2026.util.readResource
import zio.*

/** Load and validate the Day12 workshop schematic. */
def readFile(filename: String): ZIO[Any, AocError, Schematic] = readResource(filename)(parse)
