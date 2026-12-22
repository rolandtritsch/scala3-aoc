package aoc2024

import aoc2024.util.AocError
import zio.*

object Main extends ZIOAppDefault:

  private val program: ZIO[Any, AocError, Unit] =
    for
      input19 <- day19.readFile("inputs/Day19.txt")
        .tapError(e => ZIO.logError(s"Day19 input failed: $e"))
      _ <- ZIO.logDebug(s"Day19 input: $input19")
      answerDay19 = day19.part1(input19)
      _ <- ZIO.logDebug(s"Day19 part1 result: $answerDay19")
      _ <- Console.printLine(s"Day19 - part1: $answerDay19").orDie
      input23 <- day23.readFile("inputs/Day23.txt")
        .tapError(e => ZIO.logError(s"Day23 input failed: $e"))
      _ <- ZIO.logDebug(s"Day23 input: $input23")
      answerDay23 = day23.part1(input23)
      _ <- ZIO.logDebug(s"Day23 part1 result: $answerDay23")
      _ <- Console.printLine(s"Day23 - part1: $answerDay23").orDie
    yield ()

  def run: ZIO[Any, Any, Unit] = program.tapError(e => ZIO.logError(s"run failed: $e"))
end Main
