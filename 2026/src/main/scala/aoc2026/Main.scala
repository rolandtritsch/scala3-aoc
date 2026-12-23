package aoc2026

import aoc2026.util.AocError
import zio.*

object Main extends ZIOAppDefault:

  private val program: ZIO[Any, AocError, Unit] =
    for
      input01 <- day01.readFile("inputs/Day01.txt")
        .tapError(e => ZIO.logError(s"Day01 input failed: $e"))
      _ <- ZIO.logDebug(s"Day01 input: $input01")
      answerDay1 = day01.part1(input01)
      _ <- ZIO.logDebug(s"Day01 part1 result: $answerDay1")
      _ <- Console.printLine(s"Day01 - part1: ${answerDay1}").orDie
      answerDay1Part2 = day01.part2(input01)
      _ <- ZIO.logDebug(s"Day01 part2 result: $answerDay1Part2")
      _ <- Console.printLine(s"Day01 - part2: ${answerDay1Part2}").orDie
      input02 <- day02.readFile("inputs/Day02.txt")
        .tapError(e => ZIO.logError(s"Day02 input failed: $e"))
      _ <- ZIO.logDebug(s"Day02 input: $input02")
      answerDay2 = day02.part1(input02)
      _ <- ZIO.logDebug(s"Day02 part1 result: $answerDay2")
      _ <- Console.printLine(s"Day02 - part1: ${answerDay2}").orDie
      answerDay2Part2 = day02.part2(input02)
      _ <- ZIO.logDebug(s"Day02 part2 result: ${answerDay2Part2}")
      _ <- Console.printLine(s"Day02 - part2: ${answerDay2Part2}").orDie
      input03 <- day03.readFile("inputs/Day03.txt")
        .tapError(e => ZIO.logError(s"Day03 input failed: $e"))
      _ <- ZIO.logDebug(s"Day03 input: $input03")
      answerDay3 = day03.part1(input03)
      _ <- ZIO.logDebug(s"Day03 part1 result: $answerDay3")
      _ <- Console.printLine(s"Day03 - part1: ${answerDay3}").orDie
      answerDay3Part2 = day03.part2(input03)
      _ <- ZIO.logDebug(s"Day03 part2 result: $answerDay3Part2")
      _ <- Console.printLine(s"Day03 - part2: ${answerDay3Part2}").orDie
      input04 <- day04.readFile("inputs/Day04.txt")
        .tapError(e => ZIO.logError(s"Day04 input failed: $e"))
      _ <- ZIO.logDebug(s"Day04 input: $input04")
      answerDay4 = day04.part1(input04)
      _ <- ZIO.logDebug(s"Day04 part1 result: $answerDay4")
      _ <- Console.printLine(s"Day04 - part1: ${answerDay4}").orDie
      answerDay4Part2 = day04.part2(input04)
      _ <- ZIO.logDebug(s"Day04 part2 result: $answerDay4Part2")
      _ <- Console.printLine(s"Day04 - part2: ${answerDay4Part2}").orDie
      input05 <- day05.readFile("inputs/Day05.txt")
        .tapError(e => ZIO.logError(s"Day05 input failed: $e"))
      _ <- ZIO.logDebug(s"Day05 input: $input05")
      answerDay5 = day05.part1(input05)
      _ <- ZIO.logDebug(s"Day05 part1 result: $answerDay5")
      _ <- Console.printLine(s"Day05 - part1: ${answerDay5}").orDie
      answerDay5Part2 = day05.part2(input05)
      _ <- ZIO.logDebug(s"Day05 part2 result: $answerDay5Part2")
      _ <- Console.printLine(s"Day05 - part2: ${answerDay5Part2}").orDie
      input06 <- day06.readFile("inputs/Day06.txt")
        .tapError(e => ZIO.logError(s"Day06 input failed: $e"))
      _ <- ZIO.logDebug(s"Day06 input: $input06")
      answerDay6 <- ZIO.fromEither(day06.part1(input06))
        .tapError(e => ZIO.logError(s"Day06 part1 failed: $e"))
      _ <- ZIO.logDebug(s"Day06 part1 result: $answerDay6")
      _ <- Console.printLine(s"Day06 - part1: ${day06.lightIdValue(answerDay6)}").orDie
      answerDay6Part2 <- ZIO
        .fromEither(day06.part2(input06, day06.referencePlacements, day06.targetLight))
        .tapError(e => ZIO.logError(s"Day06 part2 failed: $e"))
      _ <- ZIO.logDebug(s"Day06 part2 result: $answerDay6Part2")
      _ <- Console.printLine(s"Day06 - part2: ${answerDay6Part2.x},${answerDay6Part2.y}").orDie
      input07 <- day07.readFile("inputs/Day07.txt")
        .tapError(e => ZIO.logError(s"Day07 input failed: $e"))
      _ <- ZIO.logDebug(s"Day07 input: $input07")
      answerDay7 <- ZIO.fromEither(day07.part1(input07))
        .tapError(e => ZIO.logError(s"Day07 part1 failed: $e"))
      _ <- ZIO.logDebug(s"Day07 part1 result: $answerDay7")
      _ <- Console.printLine(s"Day07 - part1: ${answerDay7.x},${answerDay7.y}").orDie
      answerDay7Part2 <- ZIO.fromEither(day07.part2(input07))
        .tapError(e => ZIO.logError(s"Day07 part2 failed: $e"))
      _ <- ZIO.logDebug(s"Day07 part2 result: $answerDay7Part2")
      _ <- Console.printLine(s"Day07 - part2: ${answerDay7Part2.x},${answerDay7Part2.y}").orDie
      input08 <- day08.readFile("inputs/Day08.txt")
        .tapError(e => ZIO.logError(s"Day08 input failed: $e"))
      _ <- ZIO.logDebug(s"Day08 input: $input08")
      answerDay8 <- ZIO.fromEither(day08.part1(input08))
        .tapError(e => ZIO.logError(s"Day08 part1 failed: $e"))
      _ <- ZIO.logDebug(s"Day08 part1 result: $answerDay8")
      _ <- Console.printLine(s"Day08 - part1: $answerDay8").orDie
      answerDay8Part2 <- ZIO.fromEither(day08.part2(input08))
        .tapError(e => ZIO.logError(s"Day08 part2 failed: $e"))
      _ <- ZIO.logDebug(s"Day08 part2 result: $answerDay8Part2")
      _ <- Console.printLine(s"Day08 - part2: $answerDay8Part2").orDie
      input09 <- day09.readFile("inputs/Day09.txt")
        .tapError(e => ZIO.logError(s"Day09 input failed: $e"))
      _ <- ZIO.logDebug(s"Day09 input: $input09")
      answerDay9 <- ZIO.fromEither(day09.part1(input09))
        .tapError(e => ZIO.logError(s"Day09 part1 failed: $e"))
      _ <- ZIO.logDebug(s"Day09 part1 result: $answerDay9")
      _ <- Console.printLine(s"Day09 - part1: $answerDay9").orDie
      answerDay9Part2 <- ZIO.fromEither(day09.part2(input09))
        .tapError(e => ZIO.logError(s"Day09 part2 failed: $e"))
      _ <- ZIO.logDebug(s"Day09 part2 result: $answerDay9Part2")
      _ <- Console.printLine(s"Day09 - part2: $answerDay9Part2").orDie
      input10 <- day10.readFile("inputs/Day10.txt")
        .tapError(e => ZIO.logError(s"Day10 input failed: $e"))
      _ <- ZIO.logDebug(s"Day10 input: $input10")
      answerDay10 <- ZIO.fromEither(day10.part1(input10))
        .tapError(e => ZIO.logError(s"Day10 part1 failed: $e"))
      _ <- ZIO.logDebug(s"Day10 part1 result: $answerDay10")
      _ <- Console.printLine(s"Day10 - part1: $answerDay10").orDie
      answerDay10Part2 <- ZIO.fromEither(day10.part2(input10))
        .tapError(e => ZIO.logError(s"Day10 part2 failed: $e"))
      _ <- ZIO.logDebug(s"Day10 part2 result: $answerDay10Part2")
      _ <- Console.printLine(s"Day10 - part2: $answerDay10Part2").orDie
      input11 <- day11.readFile("inputs/Day11.txt")
        .tapError(e => ZIO.logError(s"Day11 input failed: $e"))
      _ <- ZIO.logDebug(s"Day11 input: $input11")
      answerDay11 = day11.part1(input11)
      _ <- ZIO.logDebug(s"Day11 part1 result: $answerDay11")
      _ <- Console.printLine(s"Day11 - part1: $answerDay11").orDie
      answerDay11Part2 = day11.part2(input11)
      _ <- ZIO.logDebug(s"Day11 part2 result: $answerDay11Part2")
      _ <- Console.printLine(s"Day11 - part2: $answerDay11Part2").orDie
      input12 <- day12.readFile("inputs/Day12.txt")
        .tapError(e => ZIO.logError(s"Day12 input failed: $e"))
      _ <- ZIO.logDebug(s"Day12 input: $input12")
      answerDay12 <- ZIO.fromEither(day12.part1(input12))
        .tapError(e => ZIO.logError(s"Day12 part1 failed: $e"))
      _ <- ZIO.logDebug(s"Day12 part1 result: $answerDay12")
      _ <- Console.printLine(s"Day12 - part1: $answerDay12").orDie
    yield ()

  def run: ZIO[Any, Any, Unit] = program.tapError(e => ZIO.logError(s"run failed: $e"))
end Main
