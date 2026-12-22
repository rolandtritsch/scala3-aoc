package aoc2025

import aoc2025.util.AocError
import zio.*

object Main extends ZIOAppDefault:

  private val program: ZIO[Any, AocError, Unit] =
    for
      input01 <- day01.readFile("inputs/Day01.txt")
        .tapError(e => ZIO.logError(s"Day01 input failed: $e"))
      _ <- ZIO.logDebug(s"Day01 input: $input01")
      answerDay1 = day01.part1(input01)
      _ <- ZIO.logDebug(s"Day01 part1 result: $answerDay1")
      _ <- Console.printLine(s"Day01 - part1: $answerDay1").orDie
      input05 <- day05.readFile("inputs/Day05.txt")
        .tapError(e => ZIO.logError(s"Day05 input failed: $e"))
      _ <- ZIO.logDebug(s"Day05 input: $input05")
      answerDay5 = day05.part1(input05)
      _ <- ZIO.logDebug(s"Day05 part1 result: $answerDay5")
      _ <- Console.printLine(s"Day05 - part1: $answerDay5").orDie
    yield ()

  def run: ZIO[Any, Any, Unit] = program.tapError(e => ZIO.logError(s"run failed: $e"))
end Main
