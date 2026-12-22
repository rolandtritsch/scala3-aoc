package aoc2024.day15

import aoc2024.util.AocError
import aoc2024.util.readResource
import zio.*

/** Load and validate the Day15 warehouse map and movement list for both parts. */
def readFile(filename: String): ZIO[Any, AocError, WarehousePuzzle] = readResource(filename)(parse)
