package aoc2026.day10

import aoc2026.util.AocError
import aoc2026.util.readResource
import zio.*

/** Load and validate the Day10 robot regions. */
def readFile(filename: String): ZIO[Any, AocError, Seq[Region]] = readResource(filename)(parse)
