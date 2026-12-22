package aoc2024

import aoc2024.util.AocError
import zio.*

object Main extends ZIOAppDefault:

  // A single for-comprehension over every day overflows the Scala 3.10.1 compiler's
  // recursion limit during erasure, so the days are split into three sequenced programs.
  private val programUpToDay07: ZIO[Any, AocError, Unit] =
    for
      input1 <- day01.readFile("inputs/Day01.txt")
        .tapError(e => ZIO.logError(s"Day01 input failed: $e"))
      _ <- ZIO.logDebug(s"Day01 input: $input1")
      answerDay1 = day01.part1(input1)
      _ <- ZIO.logDebug(s"Day01 part1 result: $answerDay1")
      _ <- Console.printLine(s"Day01 - part1: $answerDay1").orDie
      answerDay1Part2 = day01.part2(input1)
      _ <- ZIO.logDebug(s"Day01 part2 result: $answerDay1Part2")
      _ <- Console.printLine(s"Day01 - part2: $answerDay1Part2").orDie
      input2 <- day02.readFile("inputs/Day02.txt")
        .tapError(e => ZIO.logError(s"Day02 input failed: $e"))
      _ <- ZIO.logDebug(s"Day02 input: $input2")
      answerDay2 = day02.part1(input2)
      _ <- ZIO.logDebug(s"Day02 part1 result: $answerDay2")
      _ <- Console.printLine(s"Day02 - part1: $answerDay2").orDie
      answerDay2Part2 = day02.part2(input2)
      _ <- ZIO.logDebug(s"Day02 part2 result: $answerDay2Part2")
      _ <- Console.printLine(s"Day02 - part2: $answerDay2Part2").orDie
      input3 <- day03.readFile("inputs/Day03.txt")
        .tapError(e => ZIO.logError(s"Day03 input failed: $e"))
      _ <- ZIO.logDebug(s"Day03 input: $input3")
      answerDay3 = day03.part1(input3)
      _ <- ZIO.logDebug(s"Day03 part1 result: $answerDay3")
      _ <- Console.printLine(s"Day03 - part1: $answerDay3").orDie
      answerDay3Part2 = day03.part2(input3)
      _ <- ZIO.logDebug(s"Day03 part2 result: $answerDay3Part2")
      _ <- Console.printLine(s"Day03 - part2: $answerDay3Part2").orDie
      input4 <- day04.readFile("inputs/Day04.txt")
        .tapError(e => ZIO.logError(s"Day04 input failed: $e"))
      _ <- ZIO.logDebug(s"Day04 input: $input4")
      answerDay4 = day04.part1(input4)
      _ <- ZIO.logDebug(s"Day04 part1 result: $answerDay4")
      _ <- Console.printLine(s"Day04 - part1: $answerDay4").orDie
      answerDay4Part2 = day04.part2(input4)
      _ <- ZIO.logDebug(s"Day04 part2 result: $answerDay4Part2")
      _ <- Console.printLine(s"Day04 - part2: $answerDay4Part2").orDie
      input5 <- day05.readFile("inputs/Day05.txt")
        .tapError(e => ZIO.logError(s"Day05 input failed: $e"))
      _ <- ZIO.logDebug(s"Day05 input: $input5")
      answerDay5 = day05.part1(input5)
      _ <- ZIO.logDebug(s"Day05 part1 result: $answerDay5")
      _ <- Console.printLine(s"Day05 - part1: $answerDay5").orDie
      answerDay5Part2 = day05.part2(input5)
      _ <- ZIO.logDebug(s"Day05 part2 result: $answerDay5Part2")
      _ <- Console.printLine(s"Day05 - part2: $answerDay5Part2").orDie
      input6 <- day06.readFile("inputs/Day06.txt")
        .tapError(e => ZIO.logError(s"Day06 input failed: $e"))
      _ <- ZIO.logDebug(s"Day06 input: $input6")
      answerDay6 = day06.part1(input6)
      _ <- ZIO.logDebug(s"Day06 part1 result: $answerDay6")
      _ <- Console.printLine(s"Day06 - part1: $answerDay6").orDie
      answerDay6Part2 = day06.part2(input6)
      _ <- ZIO.logDebug(s"Day06 part2 result: $answerDay6Part2")
      _ <- Console.printLine(s"Day06 - part2: $answerDay6Part2").orDie
      input7 <- day07.readFile("inputs/Day07.txt")
        .tapError(e => ZIO.logError(s"Day07 input failed: $e"))
      _ <- ZIO.logDebug(s"Day07 input: $input7")
      answerDay7 = day07.part1(input7)
      _ <- ZIO.logDebug(s"Day07 part1 result: $answerDay7")
      _ <- Console.printLine(s"Day07 - part1: $answerDay7").orDie
      answerDay7Part2 = day07.part2(input7)
      _ <- ZIO.logDebug(s"Day07 part2 result: $answerDay7Part2")
      _ <- Console.printLine(s"Day07 - part2: $answerDay7Part2").orDie
    yield ()

  private val programFromDay08ToDay16: ZIO[Any, AocError, Unit] =
    for
      input8 <- day08.readFile("inputs/Day08.txt")
        .tapError(e => ZIO.logError(s"Day08 input failed: $e"))
      _ <- ZIO.logDebug(s"Day08 input: $input8")
      answerDay8 = day08.part1(input8)
      _ <- ZIO.logDebug(s"Day08 part1 result: $answerDay8")
      _ <- Console.printLine(s"Day08 - part1: $answerDay8").orDie
      answerDay8Part2 = day08.part2(input8)
      _ <- ZIO.logDebug(s"Day08 part2 result: $answerDay8Part2")
      _ <- Console.printLine(s"Day08 - part2: $answerDay8Part2").orDie
      input9 <- day09.readFile("inputs/Day09.txt")
        .tapError(e => ZIO.logError(s"Day09 input failed: $e"))
      _ <- ZIO.logDebug(s"Day09 input: $input9")
      answerDay9 = day09.part1(input9)
      _ <- ZIO.logDebug(s"Day09 part1 result: $answerDay9")
      _ <- Console.printLine(s"Day09 - part1: $answerDay9").orDie
      answerDay9Part2 = day09.part2(input9)
      _ <- ZIO.logDebug(s"Day09 part2 result: $answerDay9Part2")
      _ <- Console.printLine(s"Day09 - part2: $answerDay9Part2").orDie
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
      answerDay16 <- ZIO.fromEither(
        day16.part1(input16).toRight(AocError.ValidationError("Day16 has no open path"))
      )
      _ <- ZIO.logDebug(s"Day16 part1 result: $answerDay16")
      _ <- Console.printLine(s"Day16 - part1: $answerDay16").orDie
      answerDay16Part2 <- ZIO.fromEither(
        day16.part2(input16).toRight(AocError.ValidationError("Day16 has no open path"))
      )
      _ <- ZIO.logDebug(s"Day16 part2 result: $answerDay16Part2")
      _ <- Console.printLine(s"Day16 - part2: $answerDay16Part2").orDie
    yield ()

  private val programFromDay17: ZIO[Any, AocError, Unit] =
    for
      input17 <- day17.readFile("inputs/Day17.txt")
        .tapError(e => ZIO.logError(s"Day17 input failed: $e"))
      _ <- ZIO.logDebug(s"Day17 input: $input17")
      answerDay17 = day17.part1(input17)
      _ <- ZIO.logDebug(s"Day17 part1 result: $answerDay17")
      _ <- Console.printLine(s"Day17 - part1: $answerDay17").orDie
      answerDay17Part2 <- ZIO.fromEither(day17.part2(input17).toRight(AocError.ValidationError(
        "Day17 has no register A value that reproduces the program"
      )))
      _ <- ZIO.logDebug(s"Day17 part2 result: $answerDay17Part2")
      _ <- Console.printLine(s"Day17 - part2: $answerDay17Part2").orDie
      input18 <- day18.readFile("inputs/Day18.txt")
        .tapError(e => ZIO.logError(s"Day18 input failed: $e"))
      _ <- ZIO.logDebug(s"Day18 input: $input18")
      answerDay18 <- ZIO.fromEither(
        day18.part1(input18).toRight(AocError.ValidationError("Day18 has no open path"))
      )
      _ <- ZIO.logDebug(s"Day18 part1 result: $answerDay18")
      _ <- Console.printLine(s"Day18 - part1: $answerDay18").orDie
      answerDay18Part2 <- ZIO.fromEither(
        day18.part2(input18).toRight(AocError.ValidationError("Day18 has no blocking byte"))
      )
      _ <- ZIO.logDebug(s"Day18 part2 result: $answerDay18Part2")
      _ <- Console.printLine(s"Day18 - part2: ${answerDay18Part2.x},${answerDay18Part2.y}").orDie
      input19 <- day19.readFile("inputs/Day19.txt")
        .tapError(e => ZIO.logError(s"Day19 input failed: $e"))
      _ <- ZIO.logDebug(s"Day19 input: $input19")
      answerDay19 = day19.part1(input19)
      _ <- ZIO.logDebug(s"Day19 part1 result: $answerDay19")
      _ <- Console.printLine(s"Day19 - part1: $answerDay19").orDie
      answerDay19Part2 = day19.part2(input19)
      _ <- ZIO.logDebug(s"Day19 part2 result: $answerDay19Part2")
      _ <- Console.printLine(s"Day19 - part2: $answerDay19Part2").orDie
      input20 <- day20.readFile("inputs/Day20.txt")
        .tapError(e => ZIO.logError(s"Day20 input failed: $e"))
      _ <- ZIO.logDebug(s"Day20 input: $input20")
      answerDay20 = day20.part1(input20)
      _ <- ZIO.logDebug(s"Day20 part1 result: $answerDay20")
      _ <- Console.printLine(s"Day20 - part1: $answerDay20").orDie
      answerDay20Part2 = day20.part2(input20)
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
      answerDay23 = day23.part1(input23)
      _ <- ZIO.logDebug(s"Day23 part1 result: $answerDay23")
      _ <- Console.printLine(s"Day23 - part1: $answerDay23").orDie
      answerDay23Part2 = day23.part2(input23)
      _ <- ZIO.logDebug(s"Day23 part2 result: $answerDay23Part2")
      _ <- Console.printLine(s"Day23 - part2: $answerDay23Part2").orDie
      input24 <- day24.readFile("inputs/Day24.txt")
        .tapError(e => ZIO.logError(s"Day24 input failed: $e"))
      _ <- ZIO.logDebug(s"Day24 input: $input24")
      answerDay24 = day24.part1(input24)
      _ <- ZIO.logDebug(s"Day24 part1 result: $answerDay24")
      _ <- Console.printLine(s"Day24 - part1: $answerDay24").orDie
      answerDay24Part2 <- ZIO.fromEither(
        day24.part2(input24).map(_.map(_.name).mkString(","))
          .toRight(AocError.ValidationError("Day24 output wires cannot be repaired"))
      )
      _ <- ZIO.logDebug(s"Day24 part2 result: $answerDay24Part2")
      _ <- Console.printLine(s"Day24 - part2: $answerDay24Part2").orDie
      input25 <- day25.readFile("inputs/Day25.txt")
        .tapError(e => ZIO.logError(s"Day25 input failed: $e"))
      _ <- ZIO.logDebug(s"Day25 input: $input25")
      answerDay25 = day25.part1(input25)
      _ <- ZIO.logDebug(s"Day25 part1 result: $answerDay25")
      _ <- Console.printLine(s"Day25 - part1: $answerDay25").orDie
    yield ()

  private val program: ZIO[Any, AocError, Unit] = programUpToDay07 *> programFromDay08ToDay16 *>
    programFromDay17

  def run: ZIO[Any, Any, Unit] = program.tapError(e => ZIO.logError(s"run failed: $e"))
end Main
