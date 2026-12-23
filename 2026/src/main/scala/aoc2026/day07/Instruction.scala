package aoc2026.day07

/** One location instruction from the input.
  *
  * `At` gives a fixed position, `OffsetFrom` places a location relative to another, and `Between`
  * puts a location exactly halfway between two others.
  */
enum Instruction:
  case At(location: LocationName, position: Position)
  case OffsetFrom(location: LocationName, offset: Offset, origin: LocationName)
  case Between(location: LocationName, first: LocationName, second: LocationName)
end Instruction
