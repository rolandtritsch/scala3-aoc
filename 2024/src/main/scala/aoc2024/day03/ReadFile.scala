package aoc2024.day03

import aoc2024.util.AocError
import aoc2024.util.readResource
import zio.*

/** Load and validate the Day03 corrupted memory input. */
def readFile(filename: String): ZIO[Any, AocError, Memory] = readResource(filename)(parse)
