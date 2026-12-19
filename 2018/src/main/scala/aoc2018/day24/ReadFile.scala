package aoc2018.day24

import aoc2018.util.AocError
import aoc2018.util.readResource
import zio.*

def readFile(filename: String): ZIO[Any, AocError, Seq[Group]] = readResource(filename)(parse)

private val ImmuneSystemHeader = "Immune System:"
private val InfectionHeader = "Infection:"

private val groupPattern =
  """(\d+) units each with (\d+) hit points (?:\(([^)]+)\) )?with an attack that does (\d+) (\w+) damage at initiative (\d+)"""
    .r

def parse(filename: String, input: String): Either[AocError, Seq[Group]] =
  val lines = input.linesIterator.toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "empty input"))
  else
    // Find the army section boundaries
    val immuneIdx = lines.indexWhere(_.trim == ImmuneSystemHeader)
    val infectionIdx = lines.indexWhere(_.trim == InfectionHeader)

    if immuneIdx < 0 then Left(AocError.ParseError(filename, "missing Immune System header"))
    else if infectionIdx < 0 then Left(AocError.ParseError(filename, "missing Infection header"))
    else
      val immuneLines = lines.slice(immuneIdx + 1, infectionIdx).filter(_.trim.nonEmpty)
      val infectionLines = lines.slice(infectionIdx + 1, lines.length).filter(_.trim.nonEmpty)

      for
        immuneGroups <- parseGroups(filename, ArmyType.ImmuneSystem, immuneLines)
        infectionGroups <- parseGroups(filename, ArmyType.Infection, infectionLines)
      yield immuneGroups ++ infectionGroups
    end if
  end if
end parse

private def parseGroups(
    filename: String,
    army: ArmyType,
    lines: Seq[String],
): Either[AocError, Seq[Group]] = lines.zipWithIndex
  .foldLeft[Either[AocError, Seq[Group]]](Right(Seq.empty)) {
    case (Right(groups), (line, idx)) => parseGroup(filename, army, line, idx + 1).map(groups :+ _)
    case (left, _)                    => left
  }
end parseGroups

private def parseGroup(
    filename: String,
    army: ArmyType,
    line: String,
    lineNum: Int,
): Either[AocError, Group] =
  line match
    case groupPattern(unitsStr, hpStr, modStr, dmgStr, atkTypeStr, initStr) =>
      val units = unitsStr.toInt
      val hitPoints = hpStr.toInt
      val attackDamage = dmgStr.toInt
      val initiative = initStr.toInt
      val attackType = AttackType(atkTypeStr)

      val (weaknesses, immunities) = Option(modStr) match
        case Some(m) => parseModifiers(m)
        case None    => (Set.empty[AttackType], Set.empty[AttackType])

      Right(Group(
        army = army,
        units = units,
        hitPoints = hitPoints,
        weaknesses = weaknesses,
        immunities = immunities,
        attackDamage = attackDamage,
        attackType = attackType,
        initiative = initiative,
      ))

    case _ =>
      Left(AocError.ParseError(filename, s"line $lineNum: unrecognized group format: $line"))
  end match
end parseGroup

private def parseModifiers(modStr: String): (Set[AttackType], Set[AttackType]) =
  val parts = modStr.split("; ").map(_.trim)

  val weaknesses = parts.withFilter(_.startsWith("weak to "))
    .flatMap(_.stripPrefix("weak to ").split(", ").map(AttackType.apply)).toSet

  val immunities = parts.withFilter(_.startsWith("immune to "))
    .flatMap(_.stripPrefix("immune to ").split(", ").map(AttackType.apply)).toSet

  (weaknesses, immunities)
end parseModifiers
