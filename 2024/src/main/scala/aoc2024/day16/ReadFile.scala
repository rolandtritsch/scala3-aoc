package aoc2024.day16

import aoc2024.util.AocError
import aoc2024.util.readResource
import zio.*

/** Load and validate the Day16 maze map for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Maze] = readResource(filename)(parse)
