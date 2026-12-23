package aoc2026.day05

import aoc2026.util.AocError
import aoc2026.util.readResource
import zio.*

/** Load and validate the Day05 microwave buttons. */
def readFile(filename: String): ZIO[Any, AocError, Seq[Button]] = readResource(filename)(parse)
