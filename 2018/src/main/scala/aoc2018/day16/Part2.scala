package aoc2018.day16

import scala.annotation.tailrec

/** @return
  *   the value in register 0 after running the test program with the numeric opcode assignments
  *   deduced from the samples.
  */
def part2(input: Input): Int =
  val opcodes = deducedOpcodes(input.samples)
  val finalRegisters = input.program
    .foldLeft(Registers(Vector(0, 0, 0, 0))) { (registers, instruction) =>
      execute(opcodes(instruction.opcode), registers, instruction.a, instruction.b, instruction.c)
    }
  finalRegisters.values(0)
end part2

/** Deduce which `Opcode` each numeric opcode (0 through 15) denotes: intersect, for every sample,
  * the opcodes that reproduce its `After:` state, then resolve singletons by pruning each
  * discovered opcode from the remaining candidates until every number is fixed.
  */
private def deducedOpcodes(samples: Seq[Sample]): Vector[Opcode] =
  val all = Opcode.values.toSet
  val candidates = samples
    .foldLeft((0 until Opcode.values.length).map(_ -> all).toMap) { (current, sample) =>
      val number = sample.instruction.opcode
      current.updated(number, current(number) & matchingOpcodes(sample))
    }
  resolve(candidates, Map.empty).toVector.sortBy(_._1).map(_._2)
end deducedOpcodes

@tailrec
private def resolve(candidates: Map[Int, Set[Opcode]], fixed: Map[Int, Opcode]): Map[Int, Opcode] =
  if candidates.isEmpty then fixed
  else
    candidates
      .collectFirst { case (number, ops) if ops.size == 1 => (number, ops.headOption) } match
      case Some((number, Some(opcode))) =>
        val pruned = candidates.removed(number).map { case (n, ops) => n -> ops.excl(opcode) }
        resolve(pruned, fixed.updated(number, opcode))
      case _ => fixed
  end if
end resolve
