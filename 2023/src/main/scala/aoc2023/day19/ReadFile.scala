package aoc2023.day19

import aoc2023.util.AocError
import aoc2023.util.readResource
import zio.*

/** Load and validate the Day19 workflows and parts for both parts. */
def readFile(filename: String): ZIO[Any, AocError, SortingSystem] = readResource(filename)(parse)
