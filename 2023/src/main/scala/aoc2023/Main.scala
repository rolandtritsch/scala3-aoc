package aoc2023

import aoc2023.util.AocError
import zio.*

object Main extends ZIOAppDefault:

  // A single for-comprehension over every day overflows the Scala 3.10.1 compiler's
  // recursion limit during erasure, so the days are split into two sequenced programs.
  private val programUpToDay16: ZIO[Any, AocError, Unit] =
    for
      input01 <- day01.readFile("inputs/Day01.txt")
        .tapError(e => ZIO.logError(s"Day01 input failed: $e"))
      _ <- ZIO.logDebug(s"Day01 input: $input01")
      answerDay01 <- ZIO.fromEither(
        day01.part1(input01)
          .toRight(AocError.ValidationError("Day01 part1 needs a decimal digit on every line"))
      ).tapError(e => ZIO.logError(s"Day01 part1 failed: $e"))
      _ <- ZIO.logDebug(s"Day01 part1 result: $answerDay01")
      _ <- Console.printLine(s"Day01 - part1: $answerDay01").orDie
      answerDay01Part2 <- ZIO.fromEither(
        day01.part2(input01)
          .toRight(AocError.ValidationError("Day01 part2 needs a digit on every line"))
      ).tapError(e => ZIO.logError(s"Day01 part2 failed: $e"))
      _ <- ZIO.logDebug(s"Day01 part2 result: $answerDay01Part2")
      _ <- Console.printLine(s"Day01 - part2: $answerDay01Part2").orDie
      input02 <- day02.readFile("inputs/Day02.txt")
        .tapError(e => ZIO.logError(s"Day02 input failed: $e"))
      _ <- ZIO.logDebug(s"Day02 input: $input02")
      answerDay02 = day02.part1(input02)
      _ <- ZIO.logDebug(s"Day02 part1 result: $answerDay02")
      _ <- Console.printLine(s"Day02 - part1: $answerDay02").orDie
      answerDay02Part2 = day02.part2(input02)
      _ <- ZIO.logDebug(s"Day02 part2 result: $answerDay02Part2")
      _ <- Console.printLine(s"Day02 - part2: $answerDay02Part2").orDie
      input03 <- day03.readFile("inputs/Day03.txt")
        .tapError(e => ZIO.logError(s"Day03 input failed: $e"))
      _ <- ZIO.logDebug(s"Day03 input: $input03")
      answerDay03 = day03.part1(input03)
      _ <- ZIO.logDebug(s"Day03 part1 result: $answerDay03")
      _ <- Console.printLine(s"Day03 - part1: $answerDay03").orDie
      answerDay03Part2 = day03.part2(input03)
      _ <- ZIO.logDebug(s"Day03 part2 result: $answerDay03Part2")
      _ <- Console.printLine(s"Day03 - part2: $answerDay03Part2").orDie
      input04 <- day04.readFile("inputs/Day04.txt")
        .tapError(e => ZIO.logError(s"Day04 input failed: $e"))
      _ <- ZIO.logDebug(s"Day04 input: $input04")
      answerDay04 = day04.part1(input04)
      _ <- ZIO.logDebug(s"Day04 part1 result: $answerDay04")
      _ <- Console.printLine(s"Day04 - part1: $answerDay04").orDie
      answerDay04Part2 = day04.part2(input04)
      _ <- ZIO.logDebug(s"Day04 part2 result: $answerDay04Part2")
      _ <- Console.printLine(s"Day04 - part2: $answerDay04Part2").orDie
      input05 <- day05.readFile("inputs/Day05.txt")
        .tapError(e => ZIO.logError(s"Day05 input failed: $e"))
      _ <- ZIO.logDebug(s"Day05 input: $input05")
      answerDay05 = day05.part1(input05)
      _ <- ZIO.logDebug(s"Day05 part1 result: $answerDay05")
      _ <- Console.printLine(s"Day05 - part1: $answerDay05").orDie
      answerDay05Part2 <- ZIO.fromEither(day05.part2(input05))
        .tapError(e => ZIO.logError(s"Day05 part2 failed: $e"))
      _ <- ZIO.logDebug(s"Day05 part2 result: $answerDay05Part2")
      _ <- Console.printLine(s"Day05 - part2: $answerDay05Part2").orDie
      input06 <- day06.readFile("inputs/Day06.txt")
        .tapError(e => ZIO.logError(s"Day06 input failed: $e"))
      _ <- ZIO.logDebug(s"Day06 input: $input06")
      answerDay06 = day06.part1(input06)
      _ <- ZIO.logDebug(s"Day06 part1 result: $answerDay06")
      _ <- Console.printLine(s"Day06 - part1: $answerDay06").orDie
      answerDay06Part2 <- ZIO.fromEither(
        day06.part2(input06).toRight(AocError.ValidationError("Day06 kerning race exceeds a Long"))
      ).tapError(e => ZIO.logError(s"Day06 part2 failed: $e"))
      _ <- ZIO.logDebug(s"Day06 part2 result: $answerDay06Part2")
      _ <- Console.printLine(s"Day06 - part2: $answerDay06Part2").orDie
      input07 <- day07.readFile("inputs/Day07.txt")
        .tapError(e => ZIO.logError(s"Day07 input failed: $e"))
      _ <- ZIO.logDebug(s"Day07 input: $input07")
      answerDay07 = day07.part1(input07)
      _ <- ZIO.logDebug(s"Day07 part1 result: $answerDay07")
      _ <- Console.printLine(s"Day07 - part1: $answerDay07").orDie
      answerDay07Part2 = day07.part2(input07)
      _ <- ZIO.logDebug(s"Day07 part2 result: $answerDay07Part2")
      _ <- Console.printLine(s"Day07 - part2: $answerDay07Part2").orDie
      input08 <- day08.readFile("inputs/Day08.txt")
        .tapError(e => ZIO.logError(s"Day08 input failed: $e"))
      _ <- ZIO.logDebug(s"Day08 input: $input08")
      answerDay08 <- ZIO.fromEither(
        day08.part1(input08).toRight(AocError.ValidationError("Day08 never reaches ZZZ"))
      ).tapError(e => ZIO.logError(s"Day08 part1 failed: $e"))
      _ <- ZIO.logDebug(s"Day08 part1 result: $answerDay08")
      _ <- Console.printLine(s"Day08 - part1: $answerDay08").orDie
      answerDay08Part2 <- ZIO.fromEither(
        day08.part2(input08).toRight(AocError.ValidationError("Day08 ghosts never meet on Z nodes"))
      ).tapError(e => ZIO.logError(s"Day08 part2 failed: $e"))
      _ <- ZIO.logDebug(s"Day08 part2 result: $answerDay08Part2")
      _ <- Console.printLine(s"Day08 - part2: $answerDay08Part2").orDie
      input09 <- day09.readFile("inputs/Day09.txt")
        .tapError(e => ZIO.logError(s"Day09 input failed: $e"))
      _ <- ZIO.logDebug(s"Day09 input: $input09")
      answerDay09 = day09.part1(input09)
      _ <- ZIO.logDebug(s"Day09 part1 result: $answerDay09")
      _ <- Console.printLine(s"Day09 - part1: $answerDay09").orDie
      answerDay09Part2 = day09.part2(input09)
      _ <- ZIO.logDebug(s"Day09 part2 result: $answerDay09Part2")
      _ <- Console.printLine(s"Day09 - part2: $answerDay09Part2").orDie
      input10 <- day10.readFile("inputs/Day10.txt")
        .tapError(e => ZIO.logError(s"Day10 input failed: $e"))
      _ <- ZIO.logDebug(s"Day10 input: $input10")
      answerDay10 = day10.part1(input10)
      _ <- ZIO.logDebug(s"Day10 part1 result: $answerDay10")
      _ <- Console.printLine(s"Day10 - part1: $answerDay10").orDie
      answerDay10Part2 = day10.part2(input10)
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
      answerDay12 = day12.part1(input12)
      _ <- ZIO.logDebug(s"Day12 part1 result: $answerDay12")
      _ <- Console.printLine(s"Day12 - part1: $answerDay12").orDie
      answerDay12Part2 = day12.part2(input12)
      _ <- ZIO.logDebug(s"Day12 part2 result: $answerDay12Part2")
      _ <- Console.printLine(s"Day12 - part2: $answerDay12Part2").orDie
      input13 <- day13.readFile("inputs/Day13.txt")
        .tapError(e => ZIO.logError(s"Day13 input failed: $e"))
      _ <- ZIO.logDebug(s"Day13 input: $input13")
      answerDay13 = day13.part1(input13)
      _ <- ZIO.logDebug(s"Day13 part1 result: $answerDay13")
      _ <- Console.printLine(s"Day13 - part1: $answerDay13").orDie
      answerDay13Part2 = day13.part2(input13)
      _ <- ZIO.logDebug(s"Day13 part2 result: $answerDay13Part2")
      _ <- Console.printLine(s"Day13 - part2: $answerDay13Part2").orDie
      input14 <- day14.readFile("inputs/Day14.txt")
        .tapError(e => ZIO.logError(s"Day14 input failed: $e"))
      _ <- ZIO.logDebug(s"Day14 input: $input14")
      answerDay14 = day14.part1(input14)
      _ <- ZIO.logDebug(s"Day14 part1 result: $answerDay14")
      _ <- Console.printLine(s"Day14 - part1: $answerDay14").orDie
      answerDay14Part2 = day14.part2(input14)
      _ <- ZIO.logDebug(s"Day14 part2 result: $answerDay14Part2")
      _ <- Console.printLine(s"Day14 - part2: $answerDay14Part2").orDie
      input15 <- day15.readFile("inputs/Day15.txt")
        .tapError(e => ZIO.logError(s"Day15 input failed: $e"))
      _ <- ZIO.logDebug(s"Day15 input: $input15")
      answerDay15 = day15.part1(input15)
      _ <- ZIO.logDebug(s"Day15 part1 result: $answerDay15")
      _ <- Console.printLine(s"Day15 - part1: $answerDay15").orDie
      answerDay15Part2 = day15.part2(input15)
      _ <- ZIO.logDebug(s"Day15 part2 result: $answerDay15Part2")
      _ <- Console.printLine(s"Day15 - part2: $answerDay15Part2").orDie
      input16 <- day16.readFile("inputs/Day16.txt")
        .tapError(e => ZIO.logError(s"Day16 input failed: $e"))
      _ <- ZIO.logDebug(s"Day16 input: $input16")
      answerDay16 = day16.part1(input16)
      _ <- ZIO.logDebug(s"Day16 part1 result: $answerDay16")
      _ <- Console.printLine(s"Day16 - part1: $answerDay16").orDie
      answerDay16Part2 = day16.part2(input16)
      _ <- ZIO.logDebug(s"Day16 part2 result: $answerDay16Part2")
      _ <- Console.printLine(s"Day16 - part2: $answerDay16Part2").orDie
    yield ()

  // Added as a separate program because one more binding in the main for-comprehension
  // overflows the Scala 3.10.1 compiler's erasure recursion limit.
  private def day19Program: ZIO[Any, AocError, Unit] =
    for
      input19 <- day19.readFile("inputs/Day19.txt")
        .tapError(e => ZIO.logError(s"Day19 input failed: $e"))
      _ <- ZIO.logDebug(s"Day19 input: $input19")
      answerDay19 = day19.part1(input19)
      _ <- ZIO.logDebug(s"Day19 part1 result: $answerDay19")
      _ <- Console.printLine(s"Day19 - part1: $answerDay19").orDie
      answerDay19Part2 = day19.part2(input19)
      _ <- ZIO.logDebug(s"Day19 part2 result: $answerDay19Part2")
      _ <- Console.printLine(s"Day19 - part2: $answerDay19Part2").orDie
    yield ()
  end day19Program

  private val programFromDay17: ZIO[Any, AocError, Unit] =
    for
      input17 <- day17.readFile("inputs/Day17.txt")
        .tapError(e => ZIO.logError(s"Day17 input failed: $e"))
      _ <- ZIO.logDebug(s"Day17 input: $input17")
      answerDay17 <- ZIO
        .fromEither(day17.part1(input17).toRight(AocError.ValidationError("Day17 has no route")))
        .tapError(e => ZIO.logError(s"Day17 part1 failed: $e"))
      _ <- ZIO.logDebug(s"Day17 part1 result: $answerDay17")
      _ <- Console.printLine(s"Day17 - part1: $answerDay17").orDie
      answerDay17Part2 <- ZIO
        .fromEither(day17.part2(input17).toRight(AocError.ValidationError("Day17 has no route")))
        .tapError(e => ZIO.logError(s"Day17 part2 failed: $e"))
      _ <- ZIO.logDebug(s"Day17 part2 result: $answerDay17Part2")
      _ <- Console.printLine(s"Day17 - part2: $answerDay17Part2").orDie
      input18 <- day18.readFile("inputs/Day18.txt")
        .tapError(e => ZIO.logError(s"Day18 input failed: $e"))
      _ <- ZIO.logDebug(s"Day18 input: $input18")
      answerDay18 = day18.part1(input18)
      _ <- ZIO.logDebug(s"Day18 part1 result: $answerDay18")
      _ <- Console.printLine(s"Day18 - part1: $answerDay18").orDie
      answerDay18Part2 = day18.part2(input18)
      _ <- ZIO.logDebug(s"Day18 part2 result: $answerDay18Part2")
      _ <- Console.printLine(s"Day18 - part2: $answerDay18Part2").orDie *> day19Program
      input20 <- day20.readFile("inputs/Day20.txt")
        .tapError(e => ZIO.logError(s"Day20 input failed: $e"))
      _ <- ZIO.logDebug(s"Day20 input: $input20")
      answerDay20 = day20.part1(input20)
      _ <- ZIO.logDebug(s"Day20 part1 result: $answerDay20")
      _ <- Console.printLine(s"Day20 - part1: $answerDay20").orDie
      answerDay20Part2 <- ZIO.fromEither(
        day20.part2(input20).toRight(AocError.ValidationError("Day20 never pulses rx low"))
      ).tapError(e => ZIO.logError(s"Day20 part2 failed: $e"))
      _ <- ZIO.logDebug(s"Day20 part2 result: $answerDay20Part2")
      _ <- Console.printLine(s"Day20 - part2: $answerDay20Part2").orDie
      input21 <- day21.readFile("inputs/Day21.txt")
        .tapError(e => ZIO.logError(s"Day21 input failed: $e"))
      _ <- ZIO.logDebug(s"Day21 input: $input21")
      answerDay21 = day21.part1(input21)
      _ <- ZIO.logDebug(s"Day21 part1 result: $answerDay21")
      _ <- Console.printLine(s"Day21 - part1: $answerDay21").orDie
      answerDay21Part2 = day21.part2(input21)
      _ <- ZIO.logDebug(s"Day21 part2 result: $answerDay21Part2")
      _ <- Console.printLine(s"Day21 - part2: $answerDay21Part2").orDie
      input22 <- day22.readFile("inputs/Day22.txt")
        .tapError(e => ZIO.logError(s"Day22 input failed: $e"))
      _ <- ZIO.logDebug(s"Day22 input: $input22")
      answerDay22 = day22.part1(input22)
      _ <- ZIO.logDebug(s"Day22 part1 result: $answerDay22")
      _ <- Console.printLine(s"Day22 - part1: $answerDay22").orDie
      answerDay22Part2 = day22.part2(input22)
      _ <- ZIO.logDebug(s"Day22 part2 result: $answerDay22Part2")
      _ <- Console.printLine(s"Day22 - part2: $answerDay22Part2").orDie
      input23 <- day23.readFile("inputs/Day23.txt")
        .tapError(e => ZIO.logError(s"Day23 input failed: $e"))
      _ <- ZIO.logDebug(s"Day23 input: $input23")
      answerDay23 <- ZIO
        .fromEither(day23.part1(input23).toRight(AocError.ValidationError("Day23 has no hike")))
        .tapError(e => ZIO.logError(s"Day23 part1 failed: $e"))
      _ <- Console.printLine(s"Day23 - part1: $answerDay23").orDie
      answerDay23Part2 <- ZIO
        .fromEither(day23.part2(input23).toRight(AocError.ValidationError("Day23 has no hike")))
        .tapError(e => ZIO.logError(s"Day23 part2 failed: $e"))
      _ <- Console.printLine(s"Day23 - part2: $answerDay23Part2").orDie
      input24 <- day24.readFile("inputs/Day24.txt")
        .tapError(e => ZIO.logError(s"Day24 input failed: $e"))
      _ <- ZIO.logDebug(s"Day24 input: $input24")
      answerDay24 = day24.part1(input24, day24.defaultTestArea)
      _ <- ZIO.logDebug(s"Day24 part1 result: $answerDay24")
      _ <- Console.printLine(s"Day24 - part1: $answerDay24").orDie
      answerDay24Part2 <- ZIO.fromEither(
        day24.part2(input24)
          .toRight(AocError.ValidationError("Day24 has no rock trajectory hitting every hailstone"))
      ).tapError(e => ZIO.logError(s"Day24 part2 failed: $e"))
      _ <- ZIO.logDebug(s"Day24 part2 result: $answerDay24Part2")
      _ <- Console.printLine(s"Day24 - part2: $answerDay24Part2").orDie
      input25 <- day25.readFile("inputs/Day25.txt")
        .tapError(e => ZIO.logError(s"Day25 input failed: $e"))
      _ <- ZIO.logDebug(s"Day25 input: $input25")
      answerDay25 <- ZIO.fromEither(
        day25.part1(input25).toRight(AocError.ValidationError("Day25 has no three-wire cut"))
      ).tapError(e => ZIO.logError(s"Day25 part1 failed: $e"))
      _ <- Console.printLine(s"Day25 - part1: $answerDay25").orDie
    yield ()

  private val program: ZIO[Any, AocError, Unit] = programUpToDay16 *> programFromDay17

  def run: ZIO[Any, Any, Unit] = program.tapError(e => ZIO.logError(s"run failed: $e"))
end Main
