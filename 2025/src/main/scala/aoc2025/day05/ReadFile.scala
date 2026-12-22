package aoc2025.day05

import aoc2025.util.AocError
import aoc2025.util.readResource
import zio.*

/** Load and validate the Day05 cafeteria database. */
def readFile(filename: String): ZIO[Any, AocError, Database] = readResource(filename)(parse)
