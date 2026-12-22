package aoc2024.day24

/** The logical role a wire plays in a correct ripple-carry adder. */
private enum Role:
  case X(index: Int)
  case Y(index: Int)
  case S(index: Int)
  case A(index: Int)
  case B(index: Int)
  case C(index: Int)
  case Z(index: Int)

/** Find the eight wires whose gate outputs must be swapped for the circuit to add correctly.
  *
  * Only gate output names are swapped, so the gates' inputs and operations are intact. Propagating
  * the canonical adder roles (X/Y inputs, S/A/B/C intermediates, Z outputs) through the current
  * gates exposes the first wire whose role conflicts with its name or the gate consuming it; its
  * partner carries the role it should have, so swapping those two gate outputs repairs one pair.
  * Repeating this repair identifies all four swapped pairs.
  */
def part2(circuit: Circuit): Option[Seq[Wire]] = finalOutputIndex(circuit)
  .flatMap(lastBit => repair(circuit, circuit.gates, lastBit, Seq.empty))

/** Index of the final `z` output bit: one more than the highest `x` input bit index. */
private def finalOutputIndex(circuit: Circuit): Option[Int] = circuit.values.keys
  .flatMap(wire => inputIndex(wire, "x")).maxOption.map(_ + 1)

/** Numeric index of an input wire like `x07` with the given prefix, or None for other wires. */
private def inputIndex(wire: Wire, prefix: String): Option[Int] =
  if wire.name.startsWith(prefix) then wire.name.drop(prefix.length).toIntOption else None

/** Repeatedly propagate roles and swap the outputs of the first pair that the roles expose. */
private def repair(
    circuit: Circuit,
    gates: Seq[Gate],
    lastBit: Int,
    swaps: Seq[(Wire, Wire)],
): Option[Seq[Wire]] =
  val (roles, anomalies) = assignRoles(circuit, gates, lastBit)
  zConflict(gates, circuit, roles) match
    case Some(bad) => tryRepair(circuit, gates, lastBit, swaps, bad._1, bad._2, roles)
    case None => anomalies.flatMap(gate => expectedRoleFix(gate, roles, lastBit)).headOption match
        case Some((bad, expected)) =>
          tryRepair(circuit, gates, lastBit, swaps, bad, expected, roles)
        case None if isSolved(circuit, gates, roles, anomalies) =>
          Some(swaps.flatMap(pair => Seq(pair._1, pair._2)).sortBy(_.name))
        case None => None
end repair

/** Swap the outputs of the two wires if the partner carrying the expected role exists. */
private def tryRepair(
    circuit: Circuit,
    gates: Seq[Gate],
    lastBit: Int,
    swaps: Seq[(Wire, Wire)],
    bad: Wire,
    expected: Role,
    roles: Map[Wire, Role],
): Option[Seq[Wire]] = roles
  .collectFirst { case (partner, role) if role == expected && partner != bad => partner }
  .withFilter(_ => swaps.size < 4).flatMap { partner =>
    repair(circuit, swapOutputs(gates, bad, partner), lastBit, swaps :+ (bad, partner))
  }
end tryRepair

/** Exchange the output wire names of the two gates that currently drive `first` and `second`. */
private def swapOutputs(gates: Seq[Gate], first: Wire, second: Wire): Seq[Gate] = gates.map { gate =>
  if gate.output == first then gate.copy(output = second)
  else if gate.output == second then gate.copy(output = first)
  else gate
}

/** Find a wire named `zNN` whose assigned role is not its expected output role. */
private def zConflict(
    gates: Seq[Gate],
    circuit: Circuit,
    roles: Map[Wire, Role],
): Option[(Wire, Role)] =
  val outputs = (gates.map(_.output) ++ circuit.values.keys).distinct
  val conflicts = outputs.flatMap { wire =>
    outputIndex(wire).flatMap { index =>
      Option.when(roles.contains(wire) && roles(wire) != Role.Z(index))((index, wire))
    }
  }
  conflicts.minByOption(_._1).map { case (index, wire) => (wire, Role.Z(index)) }
end zConflict

/** Numeric index of an output wire named like `z12`, or None for any other wire. */
private def outputIndex(wire: Wire): Option[Int] =
  if wire.name.startsWith("z") then wire.name.drop(1).toIntOption else None

/** Determine which input wire of an unexplained gate should carry a different role. */
private def expectedRoleFix(
    gate: Gate,
    roles: Map[Wire, Role],
    lastBit: Int,
): Option[(Wire, Role)] =
  val firstRole = roles(gate.first)
  val secondRole = roles(gate.second)
  val outputFix = outputIndex(gate.output).flatMap { index =>
    if index >= 1 && index <= lastBit && gate.operation == Operation.Xor then
      if firstRole == Role.S(index) then Some((gate.second, Role.C(index)))
      else if secondRole == Role.S(index) then Some((gate.first, Role.C(index)))
      else if firstRole == Role.C(index) then Some((gate.second, Role.S(index)))
      else Option.when(secondRole == Role.C(index))((gate.first, Role.S(index)))
    else None
  }
  outputFix.orElse(genericRoleFix(gate, firstRole, secondRole))
end expectedRoleFix

/** Infer the missing complementary role for an AND, OR, or XOR gate from its other input. */
private def genericRoleFix(gate: Gate, firstRole: Role, secondRole: Role): Option[(Wire, Role)] =
  DefRoleFix.from(firstRole, gate.operation) match
    case Some(expected) => Some((gate.second, expected))
    case None => DefRoleFix.from(secondRole, gate.operation).map(expected => (gate.first, expected))

/** Map a known input role and operation to the role the other input must carry. */
private object DefRoleFix:

  def from(role: Role, operation: Operation): Option[Role] = PartialFunction
    .condOpt((role, operation)) {
      case (Role.S(index), Operation.Xor) => Role.C(index)
      case (Role.C(index), Operation.Xor) => Role.S(index)
      case (Role.S(index), Operation.And) => Role.C(index)
      case (Role.C(index), Operation.And) => Role.S(index)
      case (Role.A(index), Operation.Or)  => Role.B(index)
      case (Role.B(index), Operation.Or)  => Role.A(index)
    }
  end from

/** A fully repaired circuit has every gate output assigned a role and every z wire correct. */
private def isSolved(
    circuit: Circuit,
    gates: Seq[Gate],
    roles: Map[Wire, Role],
    anomalies: Seq[Gate],
): Boolean = anomalies.isEmpty && gates.forall(gate => roles.contains(gate.output)) &&
  (gates.map(_.output) ++ circuit.values.keys).distinct
    .forall(wire => outputIndex(wire).forall(index => roles.get(wire).contains(Role.Z(index))))
end isSolved

/** Propagate canonical adder roles from the inputs through every gate that becomes resolvable. */
private def assignRoles(
    circuit: Circuit,
    gates: Seq[Gate],
    lastBit: Int,
): (Map[Wire, Role], Seq[Gate]) =
  val initial = circuit.values.keys.flatMap(wire => inputRole(wire).map(role => wire -> role)).toMap
  propagate(initial, gates, Seq.empty, lastBit)
end assignRoles

/** Role of an original input wire like `x00` or `y12`. */
private def inputRole(wire: Wire): Option[Role] = inputIndex(wire, "x").map(Role.X.apply)
  .orElse(inputIndex(wire, "y").map(Role.Y.apply))

/** Resolve gates until none has both input roles known, recording those that fit no rule. */
@scala.annotation.tailrec
private def propagate(
    roles: Map[Wire, Role],
    pending: Seq[Gate],
    anomalies: Seq[Gate],
    lastBit: Int,
): (Map[Wire, Role], Seq[Gate]) =
  val (ready, rest) = pending
    .partition(gate => roles.contains(gate.first) && roles.contains(gate.second))
  if ready.isEmpty then (roles, anomalies)
  else
    val (updatedRoles, failed) = ready
      .foldLeft((roles, Seq.empty[Gate])) { case ((known, failures), gate) =>
        deriveRole(known(gate.first), known(gate.second), gate.operation, lastBit) match
          case Some(role) => (known.updated(gate.output, role), failures)
          case None       => (known, failures :+ gate)
      }
    propagate(updatedRoles, rest, anomalies ++ failed, lastBit)
end propagate

/** Role produced by combining two known roles with a gate operation, when canonical. */
private def deriveRole(
    first: Role,
    second: Role,
    operation: Operation,
    lastBit: Int,
): Option[Role] = deriveOrdered(first, second, operation, lastBit)
  .orElse(deriveOrdered(second, first, operation, lastBit))
end deriveRole

/** Canonical role derivation with the gate's inputs in one particular order. */
private def deriveOrdered(
    first: Role,
    second: Role,
    operation: Operation,
    lastBit: Int,
): Option[Role] = (first, second, operation) match
  case (Role.X(index), Role.Y(other), Operation.Xor) if index == other =>
    Some(if index == 0 then Role.Z(0) else Role.S(index))
  case (Role.X(index), Role.Y(other), Operation.And) if index == other =>
    Some(if index == 0 then Role.C(1) else Role.A(index))
  case (Role.S(index), Role.C(other), Operation.Xor) if index == other => Some(Role.Z(index))
  case (Role.S(index), Role.C(other), Operation.And) if index == other => Some(Role.B(index))
  case (Role.A(index), Role.B(other), Operation.Or) if index == other  =>
    val next = index + 1
    Some(if next == lastBit then Role.Z(lastBit) else Role.C(next))
  case _ => None
end deriveOrdered
