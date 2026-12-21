package aoc2022

import aoc2022.util.AocError
import zio.*

object Main extends ZIOAppDefault:

  private val program: ZIO[Any, AocError, Unit] =
    for
      input01 <- day01.readFile("inputs/Day01.txt")
        .tapError(e => ZIO.logError(s"Day01 input failed: $e"))
      _ <- ZIO.logDebug(s"Day01 input: $input01")
      _ <- Console.printLine(s"Day01 - part1: ${day01.part1(input01)}").orDie
      _ <- Console.printLine(s"Day01 - part2: ${day01.part2(input01)}").orDie
      input02 <- day02.readFile("inputs/Day02.txt")
        .tapError(e => ZIO.logError(s"Day02 input failed: $e"))
      _ <- ZIO.logDebug(s"Day02 input: $input02")
      _ <- Console.printLine(s"Day02 - part1: ${day02.part1(input02)}").orDie
      _ <- Console.printLine(s"Day02 - part2: ${day02.part2(input02)}").orDie
      input03 <- day03.readFile("inputs/Day03.txt")
        .tapError(e => ZIO.logError(s"Day03 input failed: $e"))
      _ <- ZIO.logDebug(s"Day03 input: $input03")
      _ <- Console.printLine(s"Day03 - part1: ${day03.part1(input03)}").orDie
      _ <- Console.printLine(s"Day03 - part2: ${day03.part2(input03)}").orDie
      input04 <- day04.readFile("inputs/Day04.txt")
        .tapError(e => ZIO.logError(s"Day04 input failed: $e"))
      _ <- ZIO.logDebug(s"Day04 input: $input04")
      _ <- Console.printLine(s"Day04 - part1: ${day04.part1(input04)}").orDie
      _ <- Console.printLine(s"Day04 - part2: ${day04.part2(input04)}").orDie
      input05 <- day05.readFile("inputs/Day05.txt")
        .tapError(e => ZIO.logError(s"Day05 input failed: $e"))
      _ <- ZIO.logDebug(s"Day05 input: $input05")
      answerDay05 <- ZIO.fromEither(
        day05.part1(input05).toRight(AocError.ValidationError("Day05 has no crate tops"))
      ).tapError(e => ZIO.logError(s"Day05 part1 failed: $e"))
      _ <- Console.printLine(s"Day05 - part1: $answerDay05").orDie
      answerDay05Part2 <- ZIO.fromEither(
        day05.part2(input05).toRight(AocError.ValidationError("Day05 has no crate tops"))
      ).tapError(e => ZIO.logError(s"Day05 part2 failed: $e"))
      _ <- Console.printLine(s"Day05 - part2: $answerDay05Part2").orDie
      input06 <- day06.readFile("inputs/Day06.txt")
        .tapError(e => ZIO.logError(s"Day06 input failed: $e"))
      _ <- ZIO.logDebug(s"Day06 input: $input06")
      answerDay06 <- ZIO.fromEither(
        day06.part1(input06).toRight(AocError.ValidationError("Day06 has no marker in input"))
      ).tapError(e => ZIO.logError(s"Day06 part1 failed: $e"))
      _ <- Console.printLine(s"Day06 - part1: $answerDay06").orDie
      answerDay06Part2 <- ZIO.fromEither(
        day06.part2(input06)
          .toRight(AocError.ValidationError("Day06 has no message marker in input"))
      ).tapError(e => ZIO.logError(s"Day06 part2 failed: $e"))
      _ <- Console.printLine(s"Day06 - part2: $answerDay06Part2").orDie
      input07 <- day07.readFile("inputs/Day07.txt")
        .tapError(e => ZIO.logError(s"Day07 input failed: $e"))
      _ <- ZIO.logDebug(s"Day07 input: $input07")
      _ <- Console.printLine(s"Day07 - part1: ${day07.part1(input07)}").orDie
      answerDay07Part2 <- ZIO.fromEither(
        day07.part2(input07).toRight(AocError.ValidationError("Day07 has no directory to delete"))
      ).tapError(e => ZIO.logError(s"Day07 part2 failed: $e"))
      _ <- Console.printLine(s"Day07 - part2: $answerDay07Part2").orDie
      input08 <- day08.readFile("inputs/Day08.txt")
        .tapError(e => ZIO.logError(s"Day08 input failed: $e"))
      _ <- ZIO.logDebug(s"Day08 input: $input08")
      _ <- Console.printLine(s"Day08 - part1: ${day08.part1(input08)}").orDie
      _ <- Console.printLine(s"Day08 - part2: ${day08.part2(input08)}").orDie
      input09 <- day09.readFile("inputs/Day09.txt")
        .tapError(e => ZIO.logError(s"Day09 input failed: $e"))
      _ <- ZIO.logDebug(s"Day09 input: $input09")
      _ <- Console.printLine(s"Day09 - part1: ${day09.part1(input09)}").orDie
      _ <- Console.printLine(s"Day09 - part2: ${day09.part2(input09)}").orDie
      input10 <- day10.readFile("inputs/Day10.txt")
        .tapError(e => ZIO.logError(s"Day10 input failed: $e"))
      _ <- ZIO.logDebug(s"Day10 input: $input10")
      _ <- Console.printLine(s"Day10 - part1: ${day10.part1(input10)}").orDie
      answerDay10Part2 <- ZIO.fromEither(day10.part2(input10))
        .tapError(e => ZIO.logError(s"Day10 part2 failed: $e"))
      _ <- Console.printLine(s"Day10 - part2: $answerDay10Part2").orDie
      input11 <- day11.readFile("inputs/Day11.txt")
        .tapError(e => ZIO.logError(s"Day11 input failed: $e"))
      _ <- ZIO.logDebug(s"Day11 input: $input11")
      _ <- Console.printLine(s"Day11 - part1: ${day11.part1(input11)}").orDie
      _ <- Console.printLine(s"Day11 - part2: ${day11.part2(input11)}").orDie
      input12 <- day12.readFile("inputs/Day12.txt")
        .tapError(e => ZIO.logError(s"Day12 input failed: $e"))
      _ <- ZIO.logDebug(s"Day12 input: $input12")
      answerDay12 <- ZIO
        .fromEither(day12.part1(input12).toRight(AocError.ValidationError("Day12 has no route")))
        .tapError(e => ZIO.logError(s"Day12 part1 failed: $e"))
      _ <- Console.printLine(s"Day12 - part1: $answerDay12").orDie
      answerDay12Part2 <- ZIO
        .fromEither(day12.part2(input12).toRight(AocError.ValidationError("Day12 has no route")))
        .tapError(e => ZIO.logError(s"Day12 part2 failed: $e"))
      _ <- Console.printLine(s"Day12 - part2: $answerDay12Part2").orDie
      input13 <- day13.readFile("inputs/Day13.txt")
        .tapError(e => ZIO.logError(s"Day13 input failed: $e"))
      _ <- ZIO.logDebug(s"Day13 input: $input13")
      _ <- Console.printLine(s"Day13 - part1: ${day13.part1(input13)}").orDie
      _ <- Console.printLine(s"Day13 - part2: ${day13.part2(input13)}").orDie
      input14 <- day14.readFile("inputs/Day14.txt")
        .tapError(e => ZIO.logError(s"Day14 input failed: $e"))
      _ <- ZIO.logDebug(s"Day14 input: $input14")
      _ <- Console.printLine(s"Day14 - part1: ${day14.part1(input14)}").orDie
      _ <- Console.printLine(s"Day14 - part2: ${day14.part2(input14)}").orDie
      input15 <- day15.readFile("inputs/Day15.txt")
        .tapError(e => ZIO.logError(s"Day15 input failed: $e"))
      _ <- ZIO.logDebug(s"Day15 input: $input15")
      _ <- Console.printLine(s"Day15 - part1: ${day15.part1(input15)}").orDie
      answerDay15Part2 <- ZIO.fromEither(
        day15.part2(input15).toRight(AocError.ValidationError("Day15 has no distress beacon"))
      ).tapError(e => ZIO.logError(s"Day15 part2 failed: $e"))
      _ <- Console.printLine(s"Day15 - part2: $answerDay15Part2").orDie
      input16 <- day16.readFile("inputs/Day16.txt")
        .tapError(e => ZIO.logError(s"Day16 input failed: $e"))
      _ <- ZIO.logDebug(s"Day16 input: $input16")
      _ <- Console.printLine(s"Day16 - part1: ${day16.part1(input16)}").orDie
      _ <- Console.printLine(s"Day16 - part2: ${day16.part2(input16)}").orDie
      input17 <- day17.readFile("inputs/Day17.txt")
        .tapError(e => ZIO.logError(s"Day17 input failed: $e"))
      _ <- ZIO.logDebug(s"Day17 input: $input17")
      _ <- Console.printLine(s"Day17 - part1: ${day17.part1(input17)}").orDie
      _ <- Console.printLine(s"Day17 - part2: ${day17.part2(input17)}").orDie
      input18 <- day18.readFile("inputs/Day18.txt")
        .tapError(e => ZIO.logError(s"Day18 input failed: $e"))
      _ <- ZIO.logDebug(s"Day18 input: $input18")
      _ <- Console.printLine(s"Day18 - part1: ${day18.part1(input18)}").orDie
      _ <- Console.printLine(s"Day18 - part2: ${day18.part2(input18)}").orDie
      input19 <- day19.readFile("inputs/Day19.txt")
        .tapError(e => ZIO.logError(s"Day19 input failed: $e"))
      _ <- ZIO.logDebug(s"Day19 input: $input19")
      _ <- Console.printLine(s"Day19 - part1: ${day19.part1(input19)}").orDie
      _ <- Console.printLine(s"Day19 - part2: ${day19.part2(input19)}").orDie
      input20 <- day20.readFile("inputs/Day20.txt")
        .tapError(e => ZIO.logError(s"Day20 input failed: $e"))
      _ <- ZIO.logDebug(s"Day20 input: $input20")
      _ <- Console.printLine(s"Day20 - part1: ${day20.part1(input20)}").orDie
      _ <- Console.printLine(s"Day20 - part2: ${day20.part2(input20)}").orDie
      input21 <- day21.readFile("inputs/Day21.txt")
        .tapError(e => ZIO.logError(s"Day21 input failed: $e"))
      _ <- ZIO.logDebug(s"Day21 input: $input21")
      part1Day21 <- ZIO.fromEither(day21.part1(input21))
        .tapError(e => ZIO.logError(s"Day21 part1 failed: $e"))
      _ <- Console.printLine(s"Day21 - part1: $part1Day21").orDie
      part2Day21 <- ZIO.fromEither(day21.part2(input21))
        .tapError(e => ZIO.logError(s"Day21 part2 failed: $e"))
      _ <- Console.printLine(s"Day21 - part2: $part2Day21").orDie
      input22 <- day22.readFile("inputs/Day22.txt")
        .tapError(e => ZIO.logError(s"Day22 input failed: $e"))
      _ <- ZIO.logDebug(s"Day22 input: $input22")
      _ <- Console.printLine(s"Day22 - part1: ${day22.part1(input22)}").orDie
      answerDay22Part2 <- ZIO.fromEither(day22.part2(input22))
        .tapError(e => ZIO.logError(s"Day22 part2 failed: $e"))
      _ <- Console.printLine(s"Day22 - part2: $answerDay22Part2").orDie
      input23 <- day23.readFile("inputs/Day23.txt")
        .tapError(e => ZIO.logError(s"Day23 input failed: $e"))
      _ <- ZIO.logDebug(s"Day23 input: $input23")
      answerDay23 <- ZIO
        .fromEither(day23.part1(input23).toRight(AocError.ValidationError("Day23 has no elves")))
      _ <- Console.printLine(s"Day23 - part1: $answerDay23").orDie
      _ <- Console.printLine(s"Day23 - part2: ${day23.part2(input23)}").orDie
      input24 <- day24.readFile("inputs/Day24.txt")
        .tapError(e => ZIO.logError(s"Day24 input failed: $e"))
      _ <- ZIO.logDebug(s"Day24 input: $input24")
      answerDay24 <- ZIO.fromEither(
        day24.part1(input24).toRight(AocError.ValidationError("Day24 has no route to the exit"))
      )
      _ <- Console.printLine(s"Day24 - part1: $answerDay24").orDie
      _ <- Console.printLine(s"Day24 - part2: ${day24.part2(input24)}").orDie
      input25 <- day25.readFile("inputs/Day25.txt")
        .tapError(e => ZIO.logError(s"Day25 input failed: $e"))
      _ <- ZIO.logDebug(s"Day25 input: $input25")
      answerDay25 = day25.part1(input25)
      _ <- Console.printLine(s"Day25 - part1: ${day25.snafuText(answerDay25)}").orDie
    yield ()

  def run: ZIO[Any, Any, Unit] = program.tapError(e => ZIO.logError(s"run failed: $e"))
end Main
