package aoc2019.day02

import scala.annotation.tailrec

import aoc2019.util.AocError

/** The complete memory of an Intcode computer: a sequence of integer values. */
opaque type Memory = Vector[Int]

object Memory:
  def apply(values: Int*): Memory = values.toVector

  extension (memory: Memory)
    def value: Vector[Int] = memory
    def apply(pos: Int): Int = memory(pos)
    def updated(pos: Int, value: Int): Memory = memory.updated(pos, value)

end Memory

/** The parsed input for Day 02: the initial Intcode program. */
final case class Input(program: Memory)

/** Parse a comma-separated string of integers into the program memory. */
def parse(filename: String, input: String): Either[AocError, Input] =
  val trimmed = input.trim
  if trimmed.isEmpty then Left(AocError.ParseError(filename, "empty input"))
  else
    trimmed.split(",").zipWithIndex.foldLeft[Either[AocError, List[Int]]](Right(List.empty)):
      case (result, (token, index)) =>
        for
          values <- result
          value <- token.toIntOption
            .toRight(AocError.ParseError(filename, s"token $index: not a valid integer: $token"))
        yield value :: values
    .map(values => Input(Memory(values.reverse*)))
end parse

/** Execute an Intcode program to completion, returning the final memory state. */
def execute(program: Memory): Memory =
  @tailrec
  def loop(memory: Memory, pc: Int): Memory = memory(pc) match
    case 1 =>
      val pos1 = memory(pc + 1)
      val pos2 = memory(pc + 2)
      val pos3 = memory(pc + 3)
      loop(memory.updated(pos3, memory(pos1) + memory(pos2)), pc + 4)
    case 2 =>
      val pos1 = memory(pc + 1)
      val pos2 = memory(pc + 2)
      val pos3 = memory(pc + 3)
      loop(memory.updated(pos3, memory(pos1) * memory(pos2)), pc + 4)
    case 99     => memory
    case opcode => memory // unreachable for valid input; halt on unknown opcode
  end loop
  loop(program, 0)
end execute
