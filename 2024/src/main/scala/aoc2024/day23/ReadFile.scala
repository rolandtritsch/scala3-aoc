package aoc2024.day23

import aoc2024.util.AocError
import aoc2024.util.readResource
import zio.*

/** Load and validate the Day23 LAN map for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Network] = readResource(filename)(parse)
