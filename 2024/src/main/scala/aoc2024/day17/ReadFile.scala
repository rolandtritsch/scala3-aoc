package aoc2024.day17

import aoc2024.util.AocError
import aoc2024.util.readResource
import zio.*

/** Load and validate the Day17 debugger dump for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Machine] = readResource(filename)(parse)
