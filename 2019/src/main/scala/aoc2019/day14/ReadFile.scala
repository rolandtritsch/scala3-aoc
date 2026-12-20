package aoc2019.day14

import aoc2019.util.AocError
import aoc2019.util.readResource
import zio.*

/** A chemical name. */
opaque type Chemical = String

object Chemical:
  def apply(s: String): Chemical = s
  val Ore: Chemical = "ORE"
  val Fuel: Chemical = "FUEL"
end Chemical

extension (c: Chemical) def show: String = c

/** A quantity of a chemical. */
final case class Quantity(chemical: Chemical, amount: Long)

/** A reaction: given inputs, produces a certain amount of output chemical. */
final case class Reaction(inputs: Seq[Quantity], output: Quantity)

/** The full set of reactions indexed by output chemical. */
final case class Reactions(byOutput: Map[Chemical, Reaction], oreFor: Map[Chemical, Long])

/** Load and validate Day14 input. */
def readFile(filename: String): ZIO[Any, AocError, Reactions] = readResource(filename)(parse)

/** Parse reaction lines into a Reactions map. */
def parse(filename: String, input: String): Either[AocError, Reactions] =
  val lines = input.trim.linesIterator.toSeq
  val parsed = lines.zipWithIndex.map { (line, idx) =>
    parseReaction(line)
      .toRight(AocError.ParseError(filename, s"line ${idx + 1}: invalid format: $line"))
  }
  val (errors, reactions) = parsed.partitionMap(identity)
  if errors.nonEmpty then Left(errors.head)
  else
    val byOutput = reactions.map(r => r.output.chemical -> r).toMap
    val oreFor = byOutput.collect {
      case (c, r) if r.inputs.length == 1 && r.inputs.head.chemical == Chemical.Ore =>
        c -> r.inputs.head.amount
    }
    Right(Reactions(byOutput, oreFor))
end parse

/** Parse a single reaction line like "10 ORE => 10 A" or "7 A, 1 B => 1 C". */
private def parseReaction(line: String): Option[Reaction] =
  val parts = line.split(" => ")
  if parts.length != 2 then None
  else
    for
      inputs <- parseQuantities(parts(0))
      output <- parseQuantity(parts(1))
    yield Reaction(inputs, output)
end parseReaction

/** Parse comma-separated quantities like "10 ORE, 2 A, 3 B". */
private def parseQuantities(s: String): Option[Seq[Quantity]] = s.split(", ").toSeq
  .foldLeft(Option(Seq.empty[Quantity])) { (acc, part) =>
    for
      qs <- acc
      q <- parseQuantity(part)
    yield qs :+ q
  }
end parseQuantities

/** Parse a single quantity like "10 ORE". */
private def parseQuantity(s: String): Option[Quantity] =
  val pattern = """(\d+) ([A-Z]+)""".r
  PartialFunction.condOpt(s.trim):
    case pattern(amount, chem) => Quantity(Chemical(chem), amount.toLong)
