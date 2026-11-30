package aoc2017.day08

import aoc2017.util.AocError
import aoc2017.util.readResource
import zio.*

def readFile(filename: String): ZIO[Any, AocError, Input] = readResource(filename)(parse)
