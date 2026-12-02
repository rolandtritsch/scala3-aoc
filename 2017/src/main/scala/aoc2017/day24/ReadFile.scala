package aoc2017.day24

import aoc2017.util.AocError
import aoc2017.util.readResource
import zio.*

/** Load and validate Day24 input: the inventory of magnetic components. */
def readFile(filename: String): ZIO[Any, AocError, Seq[Component]] = readResource(filename)(parse)

def parse(filename: String, input: String): Either[AocError, Seq[Component]] =
  val lines = input.linesIterator.map(_.trim).filter(_.nonEmpty).toVector
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected an inventory of components"))
  else
    lines.indices.foldLeft[Either[AocError, Seq[Component]]](Right(Seq.empty)) { (acc, index) =>
      for
        components <- acc
        component <- parseComponent(filename, lines(index), index + 1)
      yield components :+ component
    }
end parse

private def parseComponent(
    filename: String,
    line: String,
    position: Int,
): Either[AocError, Component] = line.split("/", -1) match
  case Array(firstRaw, secondRaw) =>
    for
      first <- parsePort(filename, firstRaw, position)
      second <- parsePort(filename, secondRaw, position)
    yield Component(first, second)
  case _ => Left(AocError.ParseError(filename, s"malformed component '$line' at line $position"))
end parseComponent

private def parsePort(filename: String, raw: String, position: Int): Either[AocError, Int] =
  raw.toIntOption match
    case Some(value) if value >= 0 => Right(value)
    case _ => Left(AocError.ParseError(filename, s"invalid port '$raw' at line $position"))
