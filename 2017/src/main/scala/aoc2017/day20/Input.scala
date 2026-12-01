package aoc2017.day20

import aoc2017.util.AocError

/** The ordered list of particles in the simulation. */
final case class Input(particles: Seq[Particle])

private val vectorPattern = "<(-?\\d+),(-?\\d+),(-?\\d+)>".r

def parse(filename: String, input: String): Either[AocError, Input] =
  val lines = input.linesIterator.toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one particle"))
  else
    lines.foldLeft[Either[AocError, Seq[Particle]]](Right(Seq.empty)) { (acc, line) =>
      for
        particles <- acc
        particle <- parseParticle(filename, line)
      yield particles :+ particle
    }.map(Input.apply)
  end if
end parse

def parseParticle(filename: String, line: String): Either[AocError, Particle] = line.trim
  .split(", ").toSeq match
  case Seq(position, velocity, acceleration) =>
    for
      p <- parseVector(filename, position)
      v <- parseVector(filename, velocity)
      a <- parseVector(filename, acceleration)
    yield Particle(p, v, a)
  case _ => Left(AocError.ParseError(filename, s"invalid particle: $line"))
end parseParticle

def parseVector(filename: String, component: String): Either[AocError, Vector3] =
  component.split("=", 2).toSeq match
    case Seq(_, raw) => raw match
        case vectorPattern(x, y, z) => Right(Vector3(x.toLong, y.toLong, z.toLong))
        case _ => Left(AocError.ParseError(filename, s"expected <x,y,z>, got: $component"))
    case _ => Left(AocError.ParseError(filename, s"expected <x,y,z>, got: $component"))
end parseVector
