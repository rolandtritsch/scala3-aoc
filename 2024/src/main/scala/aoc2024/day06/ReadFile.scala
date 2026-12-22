package aoc2024.day06

import aoc2024.util.AocError
import aoc2024.util.readResource
import zio.*

/** Load and validate the Day06 lab map for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Lab] = readResource(filename)(parse)
