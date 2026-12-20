package aoc2020.day14

import aoc2020.util.AocError
import aoc2020.util.readResource
import zio.*

/** Load, parse, and validate the Day14 docking program for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Input] = readResource(filename)(parse)
