package aoc2024.day19

import aoc2024.util.AocError
import aoc2024.util.readResource
import zio.*

/** Load and validate the Day19 onsen input for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Onsen] = readResource(filename)(parse)
