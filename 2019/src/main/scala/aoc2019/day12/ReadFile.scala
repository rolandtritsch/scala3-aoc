package aoc2019.day12

import aoc2019.util.AocError
import aoc2019.util.readResource
import zio.*

/** A 3-dimensional vector used for position or velocity. */
final case class Vec3(x: Int, y: Int, z: Int):
  def +(other: Vec3): Vec3 = Vec3(x + other.x, y + other.y, z + other.z)
  def absSum: Int = x.abs + y.abs + z.abs
end Vec3

/** A moon with a position and a velocity. */
final case class Moon(pos: Vec3, vel: Vec3):
  def potentialEnergy: Int = pos.absSum
  def kineticEnergy: Int = vel.absSum
  def totalEnergy: Int = potentialEnergy * kineticEnergy
end Moon

/** The state of the entire system of moons. */
final case class System(moons: Seq[Moon]):
  def totalEnergy: Int = moons.map(_.totalEnergy).sum
end System

/** Load and validate Day12 input. */
def readFile(filename: String): ZIO[Any, AocError, System] = readResource(filename)(parse)

/** Parse four lines of moon positions into a System. */
def parse(filename: String, input: String): Either[AocError, System] =
  val lines = input.trim.linesIterator.toSeq
  val parsed = lines.zipWithIndex.map { (line, idx) =>
    parseMoon(line)
      .toRight(AocError.ParseError(filename, s"line ${idx + 1}: invalid format: $line"))
  }
  val (errors, moons) = parsed.partitionMap(identity)
  if errors.nonEmpty then Left(errors.head) else Right(System(moons))
end parse

/** Parse a single line like "<x=-7, y=-1, z=6>" into a Moon. */
private def parseMoon(line: String): Option[Moon] =
  val pattern = """<x=\s*(-?\d+),\s*y=\s*(-?\d+),\s*z=\s*(-?\d+)>""".r
  PartialFunction.condOpt(line):
    case pattern(x, y, z) => Moon(Vec3(x.toInt, y.toInt, z.toInt), Vec3(0, 0, 0))
