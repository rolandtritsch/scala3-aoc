package aoc2025.day04

import aoc2025.util.AocError
import aoc2025.util.readResource
import zio.*

/** Load and validate the Day04 printing-department diagram. */
def readFile(filename: String): ZIO[Any, AocError, Diagram] = readResource(filename)(parse)
