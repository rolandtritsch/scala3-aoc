package aoc2017.day18

import aoc2017.util.AocError

/** A single Duet assembly instruction.
  *
  * Registers are named by a single lowercase letter. The first operand of `set`, `add`, `mul`, and
  * `mod` is always a register; every other operand is a [[Value]].
  */
enum Instruction:
  case Snd(value: Value)
  case Set(target: Char, value: Value)
  case Add(target: Char, value: Value)
  case Mul(target: Char, value: Value)
  case Mod(target: Char, value: Value)
  case Rcv(value: Value)
  case Jgz(test: Value, offset: Value)
end Instruction

object Instruction:
  private val registerName = "^([a-z])$".r

  private def parseRegister(filename: String, token: String): Either[AocError, Char] = token match
    case registerName(name) => Right(name.charAt(0))
    case _ => Left(AocError.ParseError(filename, s"expected a register, got: $token"))

  private def binaryRegister(
      filename: String,
      target: String,
      value: String,
      build: (Char, Value) => Instruction,
  ): Either[AocError, Instruction] =
    for
      register <- parseRegister(filename, target)
      operand <- Value.parse(filename, value)
    yield build(register, operand)
  end binaryRegister

  def parse(filename: String, line: String): Either[AocError, Instruction] =
    line.trim.split("\\s+").toSeq match
      case Seq("snd", x)    => Value.parse(filename, x).map(Instruction.Snd.apply)
      case Seq("set", x, y) => binaryRegister(filename, x, y, Instruction.Set.apply)
      case Seq("add", x, y) => binaryRegister(filename, x, y, Instruction.Add.apply)
      case Seq("mul", x, y) => binaryRegister(filename, x, y, Instruction.Mul.apply)
      case Seq("mod", x, y) => binaryRegister(filename, x, y, Instruction.Mod.apply)
      case Seq("rcv", x)    => Value.parse(filename, x).map(Instruction.Rcv.apply)
      case Seq("jgz", x, y) =>
        for
          test <- Value.parse(filename, x)
          offset <- Value.parse(filename, y)
        yield Instruction.Jgz(test, offset)
      case _ => Left(AocError.ParseError(filename, s"invalid instruction: $line"))
  end parse

end Instruction
