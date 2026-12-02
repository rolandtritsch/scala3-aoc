package aoc2017.day25

import aoc2017.util.AocError
import aoc2017.util.readResource
import zio.*

def readFile(filename: String): ZIO[Any, AocError, TuringMachine] = readResource(filename)(parse)

private val beginPattern = "^Begin in state ([A-Z])\\.$".r
private val checksumPattern = "^Perform a diagnostic checksum after (\\d+) steps\\.$".r
private val stateHeaderPattern = "^In state ([A-Z]):$".r
private val ifValuePattern = "^If the current value is ([01]):$".r
private val writeValuePattern = "^- Write the value ([01])\\.$".r
private val moveLeftLine = "- Move one slot to the left."
private val moveRightLine = "- Move one slot to the right."
private val continueStatePattern = "^- Continue with state ([A-Z])\\.$".r

/** Parse a Turing machine blueprint into its domain value. */
def parse(filename: String, input: String): Either[AocError, TuringMachine] =
  val lines = input.linesIterator.map(_.trim).filter(_.nonEmpty).toVector
  if lines.size < 2 then Left(AocError.ParseError(filename, "expected a blueprint header"))
  else
    for
      header <- parseHeader(filename, lines.take(2))
      states <- parseStates(filename, lines.drop(2))
      machine <- validateMachine(filename, TuringMachine(header._1, header._2, states))
    yield machine
end parse

private def parseHeader(filename: String, lines: Seq[String]): Either[AocError, (Char, Int)] =
  for
    begin <- lines.lift(0).toRight(AocError.ParseError(filename, "missing begin-state line"))
    initial <- begin match
      case beginPattern(letter) => Right(letter.charAt(0))
      case _ => Left(AocError.ParseError(filename, s"invalid begin-state line: $begin"))
    checksum <- lines.lift(1).toRight(AocError.ParseError(filename, "missing checksum line"))
    steps <- checksum match
      case checksumPattern(number) => number.toIntOption
          .toRight(AocError.ParseError(filename, s"invalid step count: $checksum"))
      case _ => Left(AocError.ParseError(filename, s"invalid checksum line: $checksum"))
  yield (initial, steps)
end parseHeader

private def parseStates(
    filename: String,
    body: Vector[String],
): Either[AocError, Map[Char, StateRules]] =
  if body.size % 9 != 0 then Left(AocError.ParseError(filename, "incomplete state definition"))
  else
    body.grouped(9).foldLeft[Either[AocError, Map[Char, StateRules]]](Right(Map.empty)) {
      case (acc, block) => acc.flatMap(states => parseStateBlock(filename, states, block))
    }
end parseStates

private def parseStateBlock(
    filename: String,
    states: Map[Char, StateRules],
    block: Vector[String],
): Either[AocError, Map[Char, StateRules]] = block.head match
  case stateHeaderPattern(letter) =>
    val name = letter.charAt(0)
    if states.contains(name) then Left(AocError.ParseError(filename, s"duplicate state $name"))
    else
      for
        zero <- parseBranch(filename, name, block.slice(1, 5))
        one <- parseBranch(filename, name, block.slice(5, 9))
        rules <- combineBranches(filename, name, zero, one)
      yield states + (name -> rules)
  case _ => Left(AocError.ParseError(filename, s"invalid state header: ${block.head}"))
end parseStateBlock

private def parseBranch(
    filename: String,
    name: Char,
    lines: Seq[String],
): Either[AocError, (Int, Rule)] =
  for
    ifLine <- lines.lift(0)
      .toRight(AocError.ParseError(filename, s"state $name missing value branch"))
    value <- ifLine match
      case ifValuePattern(v) => Right(v.toInt)
      case _ => Left(AocError.ParseError(filename, s"state $name invalid value branch: $ifLine"))
    writeLine <- lines.lift(1)
      .toRight(AocError.ParseError(filename, s"state $name missing write line"))
    write <- writeLine match
      case writeValuePattern(v) => Right(v.toInt)
      case _ => Left(AocError.ParseError(filename, s"state $name invalid write line: $writeLine"))
    moveLine <- lines.lift(2)
      .toRight(AocError.ParseError(filename, s"state $name missing move line"))
    move <- moveLine match
      case `moveLeftLine`  => Right(Direction.Left)
      case `moveRightLine` => Right(Direction.Right)
      case _ => Left(AocError.ParseError(filename, s"state $name invalid move line: $moveLine"))
    continueLine <- lines.lift(3)
      .toRight(AocError.ParseError(filename, s"state $name missing continue line"))
    next <- continueLine match
      case continueStatePattern(letter) => Right(letter.charAt(0))
      case _                            =>
        Left(AocError.ParseError(filename, s"state $name invalid continue line: $continueLine"))
  yield (value, Rule(write, move, next))
end parseBranch

private def combineBranches(
    filename: String,
    name: Char,
    zero: (Int, Rule),
    one: (Int, Rule),
): Either[AocError, StateRules] =
  if zero._1 == 0 && one._1 == 1 then Right(StateRules(zero._2, one._2))
  else Left(AocError.ParseError(filename, s"state $name must define one branch per tape value"))
end combineBranches

private def validateMachine(
    filename: String,
    machine: TuringMachine,
): Either[AocError, TuringMachine] =
  if machine.states.isEmpty then Left(AocError.ParseError(filename, "expected at least one state"))
  else if !machine.states.contains(machine.initialState) then
    Left(AocError.ParseError(filename, s"initial state ${machine.initialState} is not defined"))
  else
    val referenced = machine.states.values
      .flatMap(rules => Seq(rules.onZero.next, rules.onOne.next)).filterNot(machine.states.contains)
      .toVector.distinct
    if referenced.nonEmpty then
      Left(
        AocError.ParseError(filename, s"missing referenced state(s): ${referenced.mkString(", ")}")
      )
    else Right(machine)
end validateMachine
