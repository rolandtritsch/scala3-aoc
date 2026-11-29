package aoc2016.day25

import aoc2016.util.AocError
import aoc2016.util.readResource
import zio.*

/** Load and validate Day 25 assembunny instructions, including `out`. */
def readFile(filename: String): ZIO[Any, AocError, Seq[Instruction]] = readResource(filename)(parse)
