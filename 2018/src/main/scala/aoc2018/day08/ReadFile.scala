package aoc2018.day08

import aoc2018.util.AocError
import aoc2018.util.readResource
import zio.*

/** Load and validate Day08 input. */
def readFile(filename: String): ZIO[Any, AocError, Node] = readResource(filename)(parse)
