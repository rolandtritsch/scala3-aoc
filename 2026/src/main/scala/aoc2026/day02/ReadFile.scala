package aoc2026.day02

import aoc2026.util.AocError
import aoc2026.util.readResource
import zio.*

/** Load and validate the Day02 robot program. */
def readFile(filename: String): ZIO[Any, AocError, Seq[WaypointColor]] =
  readResource(filename)(parse)
