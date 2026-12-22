package aoc2024.day09

import aoc2024.util.AocError
import aoc2024.util.readResource
import zio.*

/** Load and validate the Day09 disk map input. */
def readFile(filename: String): ZIO[Any, AocError, DiskMap] = readResource(filename)(parse)
