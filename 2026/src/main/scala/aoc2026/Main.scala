package aoc2026

import aoc2026.util.AocError
import zio.*

object Main extends ZIOAppDefault:

  private val program: ZIO[Any, AocError, Unit] =
    for
      input07 <- day07.readFile("inputs/Day07.txt")
        .tapError(e => ZIO.logError(s"Day07 input failed: $e"))
      _ <- ZIO.logDebug(s"Day07 input: $input07")
      answerDay7 <- ZIO.fromEither(day07.part1(input07))
        .tapError(e => ZIO.logError(s"Day07 part1 failed: $e"))
      _ <- ZIO.logDebug(s"Day07 part1 result: $answerDay7")
      _ <- Console.printLine(s"Day07 - part1: ${answerDay7.x},${answerDay7.y}").orDie
      input11 <- day11.readFile("inputs/Day11.txt")
        .tapError(e => ZIO.logError(s"Day11 input failed: $e"))
      _ <- ZIO.logDebug(s"Day11 input: $input11")
      answerDay11 = day11.part1(input11)
      _ <- ZIO.logDebug(s"Day11 part1 result: $answerDay11")
      _ <- Console.printLine(s"Day11 - part1: $answerDay11").orDie
    yield ()

  def run: ZIO[Any, Any, Unit] = program.tapError(e => ZIO.logError(s"run failed: $e"))
end Main
