package aoc2023.day10

import aoc2023.util.AocError
import aoc2023.util.readResource
import zio.*

/** Load and validate the Day10 pipe maze for both parts. */
def readFile(filename: String): ZIO[Any, AocError, Maze] = readResource(filename)(parse)
