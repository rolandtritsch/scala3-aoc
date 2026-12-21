package aoc2021

import aoc2021.util.AocError
import zio.*

object Main extends ZIOAppDefault:

  private val program: ZIO[Any, AocError, Unit] =
    for
      input05 <- day05.readFile("inputs/Day05.txt")
        .tapError(e => ZIO.logError(s"Day05 input failed: $e"))
      _ <- ZIO.logDebug(s"Day05 input: $input05")
      _ <- Console.printLine(s"Day05 - part1: ${day05.part1(input05)}").orDie
      input15 <- day15.readFile("inputs/Day15.txt")
        .tapError(e => ZIO.logError(s"Day15 input failed: $e"))
      _ <- ZIO.logDebug(s"Day15 input: $input15")
      _ <- Console.printLine(s"Day15 - part1: ${day15.part1(input15)}").orDie
    yield ()

  def run: ZIO[Any, Any, Unit] = program.tapError(e => ZIO.logError(s"run failed: $e"))
end Main
