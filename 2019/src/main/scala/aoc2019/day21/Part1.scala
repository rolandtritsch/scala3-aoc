package aoc2019.day21

/** Springscript program for Part 1.
  *
  * Jump if there is a hole in any of A, B, or C, but only if D (the landing tile) is ground.
  */
private val springscript: Seq[String] =
  Seq("NOT A J", "NOT B T", "OR T J", "NOT C T", "OR T J", "AND D J", "WALK")

private def asciiCodes(line: String): Seq[Long] = line.map(_.toLong) :+ 10L

def springscriptInput: Seq[Long] = springscript.flatMap(asciiCodes)

def part1(input: Input): Long =
  val (_, outputs) = runToCompletion(VMState.initial(input.program), springscriptInput)
  outputs.find(_ > 127).getOrElse:
    val asciiStr = outputs.map(_.toInt.toChar).mkString
    throw new RuntimeException(s"Springdroid fell into space:\n$asciiStr")
end part1
