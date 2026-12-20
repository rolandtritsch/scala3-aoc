package aoc2019.day22

import aoc2019.util.AocError
import aoc2019.util.readResource
import zio.*

final case class Input(techniques: Vector[Technique])

enum Technique:
  case DealIntoNewStack
  case Cut(n: Int)
  case DealWithIncrement(n: Int)

def readFile(filename: String): ZIO[Any, AocError, Input] = readResource(filename)(parse)

def parse(filename: String, input: String): Either[AocError, Input] =
  val lines = input.trim.linesIterator.toVector
  val techniques = lines.zipWithIndex.map { (line, idx) =>
    if line == "deal into new stack" then Right(Technique.DealIntoNewStack)
    else if line.startsWith("cut ") then
      line.drop(4).toIntOption
        .map(n => Right(Technique.Cut(n)))
        .getOrElse(Left(AocError.ParseError(filename, s"line $idx: invalid cut: $line")))
    else if line.startsWith("deal with increment ") then
      line.drop("deal with increment ".length).toIntOption
        .map(n => Right(Technique.DealWithIncrement(n)))
        .getOrElse(Left(AocError.ParseError(filename, s"line $idx: invalid increment: $line")))
    else Left(AocError.ParseError(filename, s"line $idx: unrecognized technique: $line"))
  }
  techniques.foldLeft[Either[AocError, Vector[Technique]]](Right(Vector.empty)) { (acc, t) =>
    for
      ts <- acc
      t2 <- t
    yield ts :+ t2
  }.map(Input(_))
end parse
