package aoc2018.day19

/** The sixteen device opcodes, addressed by name in the Day 19 program text. */
enum Opcode:
  case Addr, Addi, Mulr, Muli, Banr, Bani, Borr, Bori
  case Setr, Seti, Gtir, Gtri, Gtrr, Eqir, Eqri, Eqrr
end Opcode

/** Translate an opcode name into its domain value, or `None` when unrecognized. */
def opcodeFrom(name: String): Option[Opcode] = opcodesByName.get(name)

private val opcodesByName: Map[String, Opcode] = Opcode.values
  .map(opcode => opcode.toString.toLowerCase(java.util.Locale.ROOT) -> opcode).toMap

/** Whether operand A names a register rather than an immediate value. */
def aIsRegister(opcode: Opcode): Boolean = opcode match
  case Opcode.Seti | Opcode.Gtir | Opcode.Eqir => false
  case _                                       => true

/** Whether operand B names a register rather than an immediate value. */
def bIsRegister(opcode: Opcode): Boolean = opcode match
  case Opcode.Addr | Opcode.Mulr | Opcode.Banr | Opcode.Borr => true
  case Opcode.Gtir | Opcode.Gtrr | Opcode.Eqir | Opcode.Eqrr => true
  case _                                                     => false

/** Apply one opcode to the six-register device, writing the result into register C. */
def execute(opcode: Opcode, registers: Vector[Int], a: Int, b: Int, c: Int): Vector[Int] =
  def read(index: Int): Int = registers(index)
  val result = opcode match
    case Opcode.Addr => read(a) + read(b)
    case Opcode.Addi => read(a) + b
    case Opcode.Mulr => read(a) * read(b)
    case Opcode.Muli => read(a) * b
    case Opcode.Banr => read(a) & read(b)
    case Opcode.Bani => read(a) & b
    case Opcode.Borr => read(a) | read(b)
    case Opcode.Bori => read(a) | b
    case Opcode.Setr => read(a)
    case Opcode.Seti => a
    case Opcode.Gtir => if a > read(b) then 1 else 0
    case Opcode.Gtri => if read(a) > b then 1 else 0
    case Opcode.Gtrr => if read(a) > read(b) then 1 else 0
    case Opcode.Eqir => if a == read(b) then 1 else 0
    case Opcode.Eqri => if read(a) == b then 1 else 0
    case Opcode.Eqrr => if read(a) == read(b) then 1 else 0
  registers.updated(c, result)
end execute
