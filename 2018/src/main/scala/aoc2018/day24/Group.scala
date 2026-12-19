package aoc2018.day24

final case class Group(
    army: ArmyType,
    units: Int,
    hitPoints: Int,
    weaknesses: Set[AttackType],
    immunities: Set[AttackType],
    attackDamage: Int,
    attackType: AttackType,
    initiative: Int,
):
  def effectivePower: Int = units * attackDamage
  def isAlive: Boolean = units > 0
end Group
