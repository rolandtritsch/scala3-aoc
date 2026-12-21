package aoc2023

import aoc2023.util.AocError
import zio.*

object Main extends ZIOAppDefault:

  private val program: ZIO[Any, AocError, Unit] =
    for
      input06 <- day06.readFile("inputs/Day06.txt")
        .tapError(e => ZIO.logError(s"Day06 input failed: $e"))
      _ <- ZIO.logDebug(s"Day06 input: $input06")
      answerDay06 = day06.part1(input06)
      _ <- ZIO.logDebug(s"Day06 part1 result: $answerDay06")
      _ <- Console.printLine(s"Day06 - part1: $answerDay06").orDie
      input08 <- day08.readFile("inputs/Day08.txt")
        .tapError(e => ZIO.logError(s"Day08 input failed: $e"))
      _ <- ZIO.logDebug(s"Day08 input: $input08")
      answerDay08 <- ZIO.fromEither(
        day08.part1(input08).toRight(AocError.ValidationError("Day08 never reaches ZZZ"))
      ).tapError(e => ZIO.logError(s"Day08 part1 failed: $e"))
      _ <- Console.printLine(s"Day08 - part1: $answerDay08").orDie
      input15 <- day15.readFile("inputs/Day15.txt")
        .tapError(e => ZIO.logError(s"Day15 input failed: $e"))
      _ <- ZIO.logDebug(s"Day15 input: $input15")
      answerDay15 = day15.part1(input15)
      _ <- ZIO.logDebug(s"Day15 part1 result: $answerDay15")
      _ <- Console.printLine(s"Day15 - part1: $answerDay15").orDie
      input16 <- day16.readFile("inputs/Day16.txt")
        .tapError(e => ZIO.logError(s"Day16 input failed: $e"))
      _ <- ZIO.logDebug(s"Day16 input: $input16")
      answerDay16 = day16.part1(input16)
      _ <- ZIO.logDebug(s"Day16 part1 result: $answerDay16")
      _ <- Console.printLine(s"Day16 - part1: $answerDay16").orDie
      input23 <- day23.readFile("inputs/Day23.txt")
        .tapError(e => ZIO.logError(s"Day23 input failed: $e"))
      _ <- ZIO.logDebug(s"Day23 input: $input23")
      answerDay23 <- ZIO
        .fromEither(day23.part1(input23).toRight(AocError.ValidationError("Day23 has no hike")))
        .tapError(e => ZIO.logError(s"Day23 part1 failed: $e"))
      _ <- Console.printLine(s"Day23 - part1: $answerDay23").orDie
    yield ()

  def run: ZIO[Any, Any, Unit] = program.tapError(e => ZIO.logError(s"run failed: $e"))
end Main
