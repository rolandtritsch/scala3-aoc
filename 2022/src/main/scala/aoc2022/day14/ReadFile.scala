package aoc2022.day14

import aoc2022.util.AocError
import aoc2022.util.readResource
import zio.*

/** Load and validate the Day14 rock scan for both parts. */
def readFile(filename: String): ZIO[Any, AocError, RockScan] = readResource(filename)(parse)
