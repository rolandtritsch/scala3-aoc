package aoc2017.day08

import aoc2017.util.AocError

final case class Instruction(target: String, op: Op, amount: Int, condition: Condition)

object Instruction:
  private val pattern = """(\w+) (inc|dec) (-?\d+) if (\w+) (==|!=|>|<|>=|<=) (-?\d+)""".r

  def parse(filename: String, line: String): Either[AocError, Instruction] = line.trim match
    case pattern(target, opStr, amountStr, condReg, condOpStr, condValStr) =>
      for
        op <- parseOp(opStr)
        amount <- amountStr.toIntOption
          .toRight(AocError.ParseError(filename, s"invalid amount: $amountStr"))
        condOp <- parseCondOp(condOpStr)
        condVal <- condValStr.toIntOption
          .toRight(AocError.ParseError(filename, s"invalid condition value: $condValStr"))
      yield Instruction(target, op, amount, Condition(condReg, condOp, condVal))
    case _ => Left(AocError.ParseError(filename, s"invalid instruction format: $line"))
  end parse

  private def parseOp(s: String): Either[AocError, Op] = s match
    case "inc" => Right(Op.Inc)
    case "dec" => Right(Op.Dec)
    case _     => Left(AocError.ParseError("", s"invalid operation: $s"))

  private def parseCondOp(s: String): Either[AocError, CondOp] = s match
    case ">"  => Right(CondOp.Gt)
    case "<"  => Right(CondOp.Lt)
    case ">=" => Right(CondOp.Ge)
    case "<=" => Right(CondOp.Le)
    case "==" => Right(CondOp.Eq)
    case "!=" => Right(CondOp.Ne)
    case _    => Left(AocError.ParseError("", s"invalid condition operator: $s"))
  end parseCondOp

end Instruction
