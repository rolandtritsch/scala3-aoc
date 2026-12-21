package aoc2023.day20

import aoc2023.util.AocError
import aoc2023.util.readResource
import zio.*

/** Load and validate the Day20 module network for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Network] = readResource(filename)(parse)
