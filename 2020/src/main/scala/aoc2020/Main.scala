package aoc2020

import aoc2020.util.AocError
import zio.*

object Main extends ZIOAppDefault:

  private val program: ZIO[Any, AocError, Unit] =
    for
      input05 <- day05.readFile("inputs/Day05.txt")
        .tapError(e => ZIO.logError(s"Day05 input failed: $e"))
      _ <- ZIO.logDebug(s"Day05 input: $input05")
      _ <- Console.printLine(s"Day05 - part1: ${day05.part1(input05)}").orDie
      _ <- Console.printLine(s"Day05 - part2: ${day05.part2(input05).fold("none")(_.toString)}")
        .orDie
      input15 <- day15.readFile("inputs/Day15.txt")
        .tapError(e => ZIO.logError(s"Day15 input failed: $e"))
      _ <- ZIO.logDebug(s"Day15 input: $input15")
      _ <- Console.printLine(s"Day15 - part1: ${day15.part1(input15)}").orDie
      _ <- Console.printLine(s"Day15 - part2: ${day15.part2(input15)}").orDie
      input21 <- day21.readFile("inputs/Day21.txt")
        .tapError(e => ZIO.logError(s"Day21 input failed: $e"))
      _ <- ZIO.logDebug(s"Day21 input: $input21")
      _ <- Console.printLine(s"Day21 - part1: ${day21.part1(input21)}").orDie
      _ <- Console.printLine(s"Day21 - part2: ${day21.part2(input21).fold("none")(value => value)}")
        .orDie
    yield ()

  def run: ZIO[Any, Any, Unit] = program.tapError(e => ZIO.logError(s"run failed: $e"))
end Main
