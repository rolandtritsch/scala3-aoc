package aoc2026.day08

import aoc2026.util.AocError
import aoc2026.util.readResource
import zio.*

/** Load and validate the Day08 seed and password parameters. */
def readFile(filename: String): ZIO[Any, AocError, Puzzle] = readResource(filename)(parse)
