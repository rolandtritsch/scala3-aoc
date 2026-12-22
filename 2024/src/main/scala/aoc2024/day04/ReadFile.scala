package aoc2024.day04

import aoc2024.util.AocError
import aoc2024.util.readResource
import zio.*

/** Load and validate the Day04 word search input. */
def readFile(filename: String): ZIO[Any, AocError, WordSearch] = readResource(filename)(parse)
