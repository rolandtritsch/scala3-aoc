package aoc2022

import aoc2022.util.AocError
import zio.*

object Main extends ZIOAppDefault:

  private val program: ZIO[Any, AocError, Unit] =
    for
      input03 <- day03.readFile("inputs/Day03.txt")
        .tapError(e => ZIO.logError(s"Day03 input failed: $e"))
      _ <- ZIO.logDebug(s"Day03 input: $input03")
      _ <- Console.printLine(s"Day03 - part1: ${day03.part1(input03)}").orDie
      input21 <- day21.readFile("inputs/Day21.txt")
        .tapError(e => ZIO.logError(s"Day21 input failed: $e"))
      _ <- ZIO.logDebug(s"Day21 input: $input21")
      part1Day21 <- ZIO.fromEither(day21.part1(input21))
        .tapError(e => ZIO.logError(s"Day21 part1 failed: $e"))
      _ <- Console.printLine(s"Day21 - part1: $part1Day21").orDie
    yield ()

  def run: ZIO[Any, Any, Unit] = program.tapError(e => ZIO.logError(s"run failed: $e"))
end Main
