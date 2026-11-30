package aoc2017.day11

import aoc2017.util.AocError

enum Direction:
  case N, NE, SE, S, SW, NW

object Direction:

  def fromString(s: String): Either[AocError, Direction] = s.trim.toLowerCase match
    case "n"  => Right(Direction.N)
    case "ne" => Right(Direction.NE)
    case "se" => Right(Direction.SE)
    case "s"  => Right(Direction.S)
    case "sw" => Right(Direction.SW)
    case "nw" => Right(Direction.NW)
    case _    => Left(AocError.ParseError("direction", s"unknown direction '$s'"))
  end fromString

end Direction
