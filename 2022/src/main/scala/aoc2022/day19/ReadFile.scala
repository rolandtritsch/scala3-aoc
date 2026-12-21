package aoc2022.day19

import aoc2022.util.AocError
import aoc2022.util.readResource
import zio.*

/** Load and validate Day19 blueprints for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Input] = readResource(filename)(parse)
