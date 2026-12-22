package aoc2024.day18

import aoc2024.util.AocError
import aoc2024.util.readResource
import zio.*

/** Load and validate the Day18 byte sequence for both parts. */
def readFile(filename: String): ZIO[Any, AocError, MemorySpace] = readResource(filename)(parse)
  .map(bytes => MemorySpace(memorySize, bytes))
