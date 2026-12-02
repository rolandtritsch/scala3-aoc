package aoc2018.day16

/** The sixteen device opcodes, whose numeric assignments are unknown and must be deduced from the
  * observed samples.
  */
enum Opcode:
  case Addr
  case Addi
  case Mulr
  case Muli
  case Banr
  case Bani
  case Borr
  case Bori
  case Setr
  case Seti
  case Gtir
  case Gtri
  case Gtrr
  case Eqir
  case Eqri
  case Eqrr
end Opcode

/** Apply one opcode to a register state, writing the result into register C.
  *
  * A and B are interpreted as register indices or literal values according to the opcode's
  * definition; C is always a register index. The four-register invariant comes from `Registers`
  * being produced only by `parse`, so indexing is safe.
  */
def execute(opcode: Opcode, registers: Registers, a: Int, b: Int, c: Int): Registers =
  val values = registers.values
  def read(index: Int): Int = values(index)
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
  registers.copy(values = values.updated(c, result))
end execute

/** The opcodes that, applied to a sample's instruction on its `Before:` state, reproduce the
  * observed `After:` state. Part 1 counts these per sample; part 2 intersects them across samples
  * to deduce each numeric opcode's meaning.
  */
def matchingOpcodes(sample: Sample): Set[Opcode] =
  val instruction = sample.instruction
  Opcode.values.filter(opcode =>
    execute(opcode, sample.before, instruction.a, instruction.b, instruction.c) == sample.after
  ).toSet
