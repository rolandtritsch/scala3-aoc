package aoc2021.day15

/** The non-negative risk level of a single cave position. */
opaque type RiskLevel = Int

private[day15] def riskLevel(value: Int): RiskLevel = value

private[day15] def riskLevelValue(level: RiskLevel): Int = level

private[day15] def parseRiskLevel(symbol: Char): Option[RiskLevel] = Option
  .when(symbol >= '0' && symbol <= '9')(riskLevel(symbol - '0'))
