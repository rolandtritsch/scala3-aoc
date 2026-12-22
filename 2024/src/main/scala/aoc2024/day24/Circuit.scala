package aoc2024.day24

import aoc2024.util.AocError

/** A validated Day24 device: initial wire values and the gates that wire them together. */
final case class Circuit(values: Map[Wire, Boolean], gates: Seq[Gate])

/** Parse the initial wire values, blank separator, and gate definitions. */
def parse(filename: String, input: String): Either[AocError, Circuit] =
  val lines = input.linesIterator.toSeq
  val separatorIndex = lines.indexWhere(_.isEmpty)
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected wire values and gates"))
  else if separatorIndex < 0 then
    Left(AocError.ParseError(filename, "expected a blank line between wire values and gates"))
  else
    for
      values <- parseValues(filename, lines.take(separatorIndex))
      gates <- parseGates(filename, lines.drop(separatorIndex + 1), separatorIndex + 2)
    yield Circuit(values, gates)
end parse

/** Parse the initial wire value section, rejecting blank, malformed, or duplicate lines. */
private def parseValues(
    filename: String,
    lines: Seq[String],
): Either[AocError, Map[Wire, Boolean]] =
  if lines.isEmpty then
    Left(AocError.ParseError(filename, "expected at least one initial wire value"))
  else
    lines.zipWithIndex.foldLeft[Either[AocError, Map[Wire, Boolean]]](Right(Map.empty)) {
      case (acc, (line, index)) => acc.flatMap { values =>
          parseValue(filename, index + 1, line).flatMap { case (wire, bit) =>
            if values.contains(wire) then
              Left(
                AocError
                  .ParseError(filename, s"line ${index + 1}: duplicate wire value ${wire.name}")
              )
            else Right(values.updated(wire, bit))
          }
        }
    }
end parseValues

/** Parse one initial wire value like `x00: 1`. */
private def parseValue(
    filename: String,
    lineNumber: Int,
    line: String,
): Either[AocError, (Wire, Boolean)] = line.split(": ", -1).toSeq match
  case Seq(name, bit) =>
    for
      wire <- parseWireName(filename, lineNumber, name)
      value <- bit match
        case "0" => Right(false)
        case "1" => Right(true)
        case _   => Left(AocError.ParseError(filename, s"line $lineNumber: expected 0 or 1: $bit"))
    yield (wire, value)
  case _ =>
    Left(AocError.ParseError(filename, s"line $lineNumber: expected a wire value like 'x00: 1'"))
end parseValue

/** Parse the gate section, rejecting malformed lines or duplicate outputs. */
private def parseGates(
    filename: String,
    lines: Seq[String],
    startLine: Int,
): Either[AocError, Seq[Gate]] =
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one gate"))
  else
    lines.zipWithIndex.foldLeft[Either[AocError, Seq[Gate]]](Right(Seq.empty)) {
      case (acc, (line, index)) =>
        val lineNumber = startLine + index
        acc.flatMap { gates =>
          parseGate(filename, lineNumber, line).flatMap { gate =>
            if gates.exists(_.output == gate.output) then
              Left(AocError.ParseError(
                filename,
                s"line $lineNumber: duplicate gate output ${gate.output.name}",
              ))
            else Right(gates :+ gate)
          }
        }
    }
end parseGates

/** Parse one gate line like `x00 AND y00 -> z00`. */
private def parseGate(filename: String, lineNumber: Int, line: String): Either[AocError, Gate] =
  line.split(" ", -1).toSeq match
    case Seq(firstName, operationName, secondName, "->", outputName) =>
      for
        first <- parseWireName(filename, lineNumber, firstName)
        second <- parseWireName(filename, lineNumber, secondName)
        output <- parseWireName(filename, lineNumber, outputName)
        operation <- parseOperation(filename, lineNumber, operationName)
      yield Gate(first, operation, second, output)
    case _ => Left(
        AocError
          .ParseError(filename, s"line $lineNumber: expected a gate like 'x00 AND y00 -> z00'")
      )
end parseGate

/** Parse a gate operation name. */
private def parseOperation(
    filename: String,
    lineNumber: Int,
    name: String,
): Either[AocError, Operation] = name match
  case "AND" => Right(Operation.And)
  case "OR"  => Right(Operation.Or)
  case "XOR" => Right(Operation.Xor)
  case _ => Left(AocError.ParseError(filename, s"line $lineNumber: unknown gate operation: $name"))
end parseOperation

/** Parse and validate a wire name. */
private def parseWireName(filename: String, lineNumber: Int, name: String): Either[AocError, Wire] =
  if isWireName(name) then Right(Wire(name))
  else Left(AocError.ParseError(filename, s"line $lineNumber: invalid wire name: $name"))

/** A wire name is one or more lowercase letters, optionally followed by digits. */
private def isWireName(name: String): Boolean =
  val letters = name.takeWhile(_.isLower)
  val digits = name.drop(letters.length)
  letters.nonEmpty && letters.forall(char => char >= 'a' && char <= 'z') &&
  digits.forall(char => char >= '0' && char <= '9')

/** Evaluate every gate whose inputs become known from the initial wire values. */
def evaluate(circuit: Circuit): Map[Wire, Boolean] =
  @scala.annotation.tailrec
  def loop(known: Map[Wire, Boolean], remaining: Seq[Gate]): Map[Wire, Boolean] =
    val (ready, pending) = remaining
      .partition(gate => known.contains(gate.first) && known.contains(gate.second))
    if ready.isEmpty then known
    else
      val updated = ready.foldLeft(known) { (values, gate) =>
        values.updated(
          gate.output,
          applyOperation(gate.operation, values(gate.first), values(gate.second)),
        )
      }
      loop(updated, pending)
  end loop
  loop(circuit.values, circuit.gates)
end evaluate

/** Apply one gate operation to its two boolean inputs. */
private def applyOperation(operation: Operation, first: Boolean, second: Boolean): Boolean =
  operation match
    case Operation.And => first && second
    case Operation.Or  => first || second
    case Operation.Xor => first != second

/** Bit index of an output wire named like `z00`, or None for any other wire. */
def outputBit(wire: Wire): Option[Int] =
  val suffix = wire.name.drop(1)
  if wire.name.startsWith("z") && suffix.nonEmpty && suffix.forall(_.isDigit) then
    suffix.toIntOption
  else None
