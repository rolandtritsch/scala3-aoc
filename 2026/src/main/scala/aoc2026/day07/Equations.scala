package aoc2026.day07

/** Every linear equation the location instructions impose on the locations' coordinates. */
def equations(instructions: Seq[Instruction]): Seq[Equation] = instructions.map(equation)

/** The linear equation one instruction imposes on the locations' coordinates. */
private def equation(instruction: Instruction): Equation = instruction match
  case Instruction.At(location, position) => Equation(
      summedTerms(Seq((location, oneFraction))),
      ExactPosition(wholeFraction(BigInt(position.x)), wholeFraction(BigInt(position.y))),
    )
  case Instruction.OffsetFrom(location, offset, origin) => Equation(
      summedTerms(Seq((location, oneFraction), (origin, negated(oneFraction)))),
      ExactPosition(wholeFraction(BigInt(offset.dx)), wholeFraction(BigInt(offset.dy))),
    )
  case Instruction.Between(location, first, second) => Equation(
      summedTerms(Seq(
        (location, wholeFraction(BigInt(2))),
        (first, negated(oneFraction)),
        (second, negated(oneFraction)),
      )),
      ExactPosition(zeroFraction, zeroFraction),
    )
end equation

/** Combine weighted locations, dropping any location whose contributions cancel. */
private def summedTerms(contributions: Seq[(LocationName, Fraction)]): Map[LocationName, Fraction] =
  contributions.foldLeft(Map.empty[LocationName, Fraction]) { case (terms, (location, weight)) =>
    val total = plus(terms.getOrElse(location, zeroFraction), weight)
    if isZero(total) then terms - location else terms.updated(location, total)
  }
