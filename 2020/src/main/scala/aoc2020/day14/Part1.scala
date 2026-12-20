package aoc2020.day14

/** Sum of every value left in memory after Part One's value-masking rules run to completion. */
def part1(input: Input): Long =
  val machine = input.instructions.foldLeft(Machine(Option.empty[Mask], Map.empty))(execute)
  machine.memory.values.foldLeft(0L)(_ + _)

/** Execute one instruction; a write before any mask leaves the value unchanged. */
private def execute(machine: Machine, instruction: Instruction): Machine = instruction match
  case Instruction.SetMask(mask)         => machine.copy(mask = Option(mask))
  case Instruction.Write(address, value) => machine
      .copy(memory = machine.memory.updated(address, applyMask(machine.mask, value)))

private def applyMask(mask: Option[Mask], value: Long): Long = mask match
  case None       => value
  case Some(bits) => maskValue(bits, value)

/** Overwrite each fixed mask bit with 0 or 1, leaving floating bits of the value untouched. */
private def maskValue(mask: Mask, value: Long): Long = mask.bits.zipWithIndex
  .foldLeft(value) { case (result, (bit, index)) =>
    val position = mask.bits.length - 1 - index
    bit match
      case MaskBit.Zero     => result & ~(1L << position)
      case MaskBit.One      => result | (1L << position)
      case MaskBit.Floating => result
  }
end maskValue
