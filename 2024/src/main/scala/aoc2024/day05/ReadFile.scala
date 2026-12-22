package aoc2024.day05

import aoc2024.util.AocError
import aoc2024.util.readResource
import zio.*

/** Load and validate the Day05 print queue input for both parts. */
def readFile(filename: String): ZIO[Any, AocError, PrintQueue] = readResource(filename)(parse)
