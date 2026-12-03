package aoc2018

import aoc2018.util.AocError
import zio.*

object Main extends ZIOAppDefault:

  private val program: ZIO[Any, AocError, Unit] =
    for
      input00 <- day00.readFile("inputs/Day00.txt")
        .tapError(e => ZIO.logError(s"Day00 input failed: $e"))
      _ <- ZIO.logDebug(s"Day00 input: $input00")
      _ <- Console.printLine(s"Day00 - part1: ${day00.part1(input00)}").orDie
      _ <- Console.printLine(s"Day00 - part2: ${day00.part2(input00)}").orDie
      input01 <- day01.readFile("inputs/Day01.txt")
        .tapError(e => ZIO.logError(s"Day01 input failed: $e"))
      _ <- ZIO.logDebug(s"Day01 input: $input01")
      _ <- Console.printLine(s"Day01 - part1: ${day01.part1(input01)}").orDie
      _ <- Console.printLine(s"Day01 - part2: ${day01.part2(input01)}").orDie
      input04 <- day04.readFile("inputs/Day04.txt")
        .tapError(e => ZIO.logError(s"Day04 input failed: $e"))
      _ <- ZIO.logDebug(s"Day04 input: $input04")
      _ <- Console.printLine(s"Day04 - part1: ${day04.part1(input04)}").orDie
      _ <- Console.printLine(s"Day04 - part2: ${day04.part2(input04)}").orDie
    yield ()

  def run: ZIO[Any, Any, Unit] = program.tapError(e => ZIO.logError(s"run failed: $e"))
end Main
