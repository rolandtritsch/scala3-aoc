package aoc2023

import aoc2023.util.AocError
import zio.*

object Main extends ZIOAppDefault:

  private val program: ZIO[Any, AocError, Unit] =
    for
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
