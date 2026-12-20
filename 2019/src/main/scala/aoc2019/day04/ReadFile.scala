package aoc2019.day04

import aoc2019.util.AocError
import aoc2019.util.readResource
import zio.*

/** Load and validate Day04 input for both parts. */
def readFile(filename: String): ZIO[Any, AocError, PasswordRange] = readResource(filename)(parse)
