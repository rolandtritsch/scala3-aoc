package aoc2016.day23

import aoc2016.util.AocError
import aoc2016.util.readResource
import zio.*

/** Load and validate Day 23 assembunny instructions, including `tgl`. */
def readFile(filename: String): ZIO[Any, AocError, Seq[Instruction]] = readResource(filename)(parse)
