package aoc2024.day17

/** Find the lowest positive register-A value whose machine output reproduces the program's values.
  *
  * The self-reproducing programs loop back to the first instruction, emitting one value from the
  * low bits of A per iteration and then shifting A right by three bits. That means the last `d`
  * outputs for an initial A come from the top `d` three-bit chunks of A alone, so those chunks can
  * be chosen from the most significant one downward, matching the output suffix at every step.
  */
def part2(machine: Machine): Option[Long] =
  val target = machine.program.values
  if target.isEmpty then None else search(machine, target, 0, 0L)

/** Extend the fixed top `depth` chunks of A by every possible next chunk in ascending order and
  * descend into the first extension whose output matches the target's trailing `depth + 1` values.
  */
private def search(machine: Machine, target: Vector[Int], depth: Int, prefix: Long): Option[Long] =
  if depth == target.size then Some(prefix)
  else
    // A positive A must have a non-zero most significant chunk; lower chunks may be zero.
    val firstChunk = if depth == 0 then 1 else 0
    (firstChunk to 7).iterator.map(chunk => prefix * 8L + chunk.toLong)
      .withFilter(candidate => outputWith(machine, candidate) == target.takeRight(depth + 1))
      .flatMap(candidate => search(machine, target, depth + 1, candidate).iterator).nextOption()
end search

/** Run the program with register A replaced by `registerA`, keeping B and C as parsed. */
private def outputWith(machine: Machine, registerA: Long): Seq[Int] =
  run(machine.copy(registers = machine.registers.copy(a = registerA)))
