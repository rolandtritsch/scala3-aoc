package aoc2026.day11

import aoc2026.util.AocError
import aoc2026.util.readResource
import zio.*

/** Load and validate the Day11 logistics software. */
def readFile(filename: String): ZIO[Any, AocError, Software] = readResource(filename)(parse)
