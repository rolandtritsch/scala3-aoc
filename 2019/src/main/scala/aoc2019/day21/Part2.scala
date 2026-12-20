package aoc2019.day21

/** Springscript program for Part 2.
  *
  * Uses extended sensor mode (RUN) with registers A-I. Jump if there is a hole in A, B, or C, but
  * only if D (the landing tile) is ground, AND either E is ground (can walk after landing) or H is
  * ground (can jump again from D).
  */
private val springscriptPart2: Seq[String] = Seq(
  "NOT A J",
  "NOT B T",
  "OR T J",
  "NOT C T",
  "OR T J",
  "AND D J",
  "NOT J T",
  "OR E T",
  "OR H T",
  "AND T J",
  "RUN",
)

private def asciiCodesPart2(line: String): Seq[Long] = line.map(_.toLong) :+ 10L

def springscriptInputPart2: Seq[Long] = springscriptPart2.flatMap(asciiCodesPart2)

def part2(input: Input): Long =
  val (_, outputs) = runToCompletion(VMState.initial(input.program), springscriptInputPart2)
  outputs.filter(_ > 127).head
