package aoc2026.day01

import aoc2026.util.AocError
import aoc2026.util.readResource
import zio.*

/** Load and validate the Day01 list of container IDs. */
def readFile(filename: String): ZIO[Any, AocError, Seq[ContainerId]] = readResource(filename)(parse)
