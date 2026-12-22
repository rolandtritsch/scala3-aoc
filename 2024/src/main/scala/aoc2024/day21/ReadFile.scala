package aoc2024.day21

import aoc2024.util.AocError
import aoc2024.util.readResource
import zio.*

/** Load and validate the Day21 door codes for both parts. */
def readFile(filename: String): ZIO[Any, AocError, DoorCodes] = readResource(filename)(parse)
