package aoc2017.day22

import aoc2017.util.AocError
import aoc2017.util.readResource
import zio.*

/** Load and validate Day22 input: the initial map of infected nodes. */
def readFile(filename: String): ZIO[Any, AocError, Graph] = readResource(filename)(parse)
