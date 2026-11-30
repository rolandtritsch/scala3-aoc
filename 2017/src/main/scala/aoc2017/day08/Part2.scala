package aoc2017.day08

import scala.collection.mutable

def part2(input: Input): Int =
  val registers = mutable.Map.empty[String, Int].withDefaultValue(0)

  def evalCondition(c: Condition): Boolean =
    val regVal = registers(c.register)
    c.op match
      case CondOp.Gt => regVal > c.value
      case CondOp.Lt => regVal < c.value
      case CondOp.Ge => regVal >= c.value
      case CondOp.Le => regVal <= c.value
      case CondOp.Eq => regVal == c.value
      case CondOp.Ne => regVal != c.value
  end evalCondition

  input.instructions.foldLeft(0) { (maxEver, instr) =>
    if evalCondition(instr.condition) then
      val current = registers(instr.target)
      val updated = instr.op match
        case Op.Inc => current + instr.amount
        case Op.Dec => current - instr.amount
      registers(instr.target) = updated
      maxEver.max(updated)
    else maxEver
  }
end part2
