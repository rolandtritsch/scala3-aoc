package aoc2025.day03

import aoc2025.util.AocError
import aoc2025.util.readResource
import zio.*

/** Load and validate the Day03 battery banks. */
def readFile(filename: String): ZIO[Any, AocError, Seq[BatteryBank]] = readResource(filename)(parse)
