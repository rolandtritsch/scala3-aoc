package aoc2024.day13

import aoc2024.util.AocError
import aoc2024.util.readResource
import zio.*

/** Load and validate the Day13 claw machine configuration input. */
def readFile(filename: String): ZIO[Any, AocError, Machines] = readResource(filename)(parse)
