package aoc2026.day04

import aoc2026.util.AocError
import aoc2026.util.readResource
import zio.*

/** Load and validate the Day04 damaged barcode list. */
def readFile(filename: String): ZIO[Any, AocError, Seq[Barcode]] = readResource(filename)(parse)
