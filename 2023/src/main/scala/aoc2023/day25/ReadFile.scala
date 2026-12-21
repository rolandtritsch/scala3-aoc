package aoc2023.day25

import aoc2023.util.AocError
import aoc2023.util.readResource
import zio.*

/** Load and validate the Day25 wiring diagram for both parts. */
def readFile(filename: String): ZIO[Any, AocError, WiringDiagram] = readResource(filename)(parse)
