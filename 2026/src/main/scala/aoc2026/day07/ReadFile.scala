package aoc2026.day07

import aoc2026.util.AocError
import aoc2026.util.readResource
import zio.*

/** Load and validate the Day07 location instructions. */
def readFile(filename: String): ZIO[Any, AocError, Puzzle] = readResource(filename)(parse)
