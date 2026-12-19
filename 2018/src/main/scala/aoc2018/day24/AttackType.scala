package aoc2018.day24

opaque type AttackType = String

object AttackType:
  def apply(name: String): AttackType = name
end AttackType

extension (at: AttackType) def name: String = at
