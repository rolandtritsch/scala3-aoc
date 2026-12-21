package aoc2021.day16

import aoc2021.util.AocError
import aoc2021.util.readResource
import zio.*

/** Load and validate the Day16 BITS transmission, decoding its outermost packet. */
def readFile(filename: String): ZIO[Any, AocError, Packet] = readResource(filename)(parse)
