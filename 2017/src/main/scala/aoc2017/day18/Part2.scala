package aoc2017.day18

import scala.annotation.tailrec
import scala.collection.immutable.Queue

/** The number of times program 1 sends a value in the concurrent Duet.
  *
  * Two programs run the same instructions concurrently, each with its own registers (program 0's
  * register `p` starts at 0, program 1's at 1) and its own receive queue. `snd` enqueues a value on
  * the other program's queue; `rcv` dequeues from its own queue, waiting until a value arrives.
  * Both programs stop once each is blocked waiting to receive from an empty queue (so neither can
  * ever send again) or runs off the end of the instruction list. Register values are held as
  * [[Long]] so `mul` never overflows before a subsequent `mod` reduces the result.
  */
def part2(input: Input): Long =
  final case class Program(id: Long, pc: Int, registers: Map[Char, Long], queue: Queue[Long])

  /** One program's execution state: its registers/queue, how many values it has sent, and the
    * values it still has to deliver to the other program.
    */
  final case class Step(program: Program, sent: Long, outgoing: Queue[Long], blocked: Boolean)

  def eval(registers: Map[Char, Long])(value: Value): Long = value match
    case Value.Register(name) => registers.getOrElse(name, 0L)
    case Value.Literal(n)     => n

  def halted(program: Program): Boolean = program.pc < 0 || program.pc >= input.instructions.size

  def blockedOnReceive(program: Program): Boolean = !halted(program) &&
    input.instructions(program.pc).isInstanceOf[Instruction.Rcv] && program.queue.isEmpty

  /** Execute instructions until the program sends, blocks on a receive, or halts. */
  @tailrec
  def runProgram(step: Step): Step =
    val program = step.program
    if halted(program) then step.copy(blocked = false)
    else
      input.instructions(program.pc) match
        case Instruction.Snd(value) =>
          val sent = eval(program.registers)(value)
          step.copy(
            program = program.copy(pc = program.pc + 1),
            sent = step.sent + 1,
            outgoing = step.outgoing.enqueue(sent),
          )
        case Instruction.Set(target, value) => runProgram(step.copy(program =
            program.copy(
              pc = program.pc + 1,
              registers = program.registers.updated(target, eval(program.registers)(value)),
            )
          ))
        case Instruction.Add(target, value) => runProgram(step.copy(program =
            program.copy(
              pc = program.pc + 1,
              registers = program.registers.updated(
                target,
                program.registers.getOrElse(target, 0L) + eval(program.registers)(value),
              ),
            )
          ))
        case Instruction.Mul(target, value) => runProgram(step.copy(program =
            program.copy(
              pc = program.pc + 1,
              registers = program.registers.updated(
                target,
                program.registers.getOrElse(target, 0L) * eval(program.registers)(value),
              ),
            )
          ))
        case Instruction.Mod(target, value) => runProgram(step.copy(program =
            program.copy(
              pc = program.pc + 1,
              registers = program.registers.updated(
                target,
                program.registers.getOrElse(target, 0L) % eval(program.registers)(value),
              ),
            )
          ))
        case Instruction.Rcv(Value.Register(target)) => program.queue.dequeueOption match
            case Some((value, rest)) => runProgram(step.copy(program =
                program.copy(
                  pc = program.pc + 1,
                  registers = program.registers.updated(target, value),
                  queue = rest,
                )
              ))
            case None => step.copy(blocked = true)
        case Instruction.Rcv(Value.Literal(_)) => step.copy(blocked = false)
            .copy(program = program.copy(pc = program.pc + 1))
        case Instruction.Jgz(test, offset) =>
          val jump =
            if eval(program.registers)(test) > 0 then
              (program.pc + eval(program.registers)(offset)).toInt
            else program.pc + 1
          runProgram(step.copy(program = program.copy(pc = jump)))
    end if
  end runProgram

  @tailrec
  def loop(step0: Step, step1: Step): Long =
    val from0 = runProgram(step0.copy(outgoing = Queue.empty))
    val from1 = runProgram(step1.copy(outgoing = Queue.empty))

    // Deliver each program's sends to the other's queue.
    val next0 = from0
      .copy(program = from0.program.copy(queue = from0.program.queue ++ from1.outgoing))
    val next1 = from1
      .copy(program = from1.program.copy(queue = from1.program.queue ++ from0.outgoing))

    val stopped0 = halted(next0.program) || blockedOnReceive(next0.program)
    val stopped1 = halted(next1.program) || blockedOnReceive(next1.program)

    if stopped0 && stopped1 then next1.sent else loop(next0, next1)
  end loop

  val step0 = Step(Program(0L, 0, Map('p' -> 0L), Queue.empty), 0L, Queue.empty, blocked = false)
  val step1 = Step(Program(1L, 0, Map('p' -> 1L), Queue.empty), 0L, Queue.empty, blocked = false)

  loop(step0, step1)
end part2
