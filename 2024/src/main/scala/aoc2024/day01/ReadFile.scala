package aoc2024.day01

import aoc2024.util.AocError
import aoc2024.util.readResource
import zio.*

/** Load and validate the Day01 location-ID lists input. */
def readFile(filename: String): ZIO[Any, AocError, LocationLists] = readResource(filename)(parse)
