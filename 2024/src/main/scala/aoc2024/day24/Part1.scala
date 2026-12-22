package aoc2024.day24

/** Compute the decimal number produced on the wires starting with `z`. */
def part1(circuit: Circuit): BigInt =
  val values = evaluate(circuit)
  val outputs = (circuit.values.keySet ++ circuit.gates.map(_.output)).toSeq
  outputs.flatMap(wire => outputBit(wire).map(bit => (bit, values.getOrElse(wire, false))))
    .foldLeft(BigInt(0)) { case (total, (bit, value)) =>
      if value then total + (BigInt(1) << bit) else total
    }
end part1
