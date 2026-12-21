package aoc2021.day22

/** One reboot step: apply `action` to every cube in `cuboid`. */
final case class Step(action: Action, cuboid: Cuboid)
