package aoc2023.day19

/** A category threshold a part rating is compared against. */
case class Condition(category: Category, operator: Operator, threshold: Int)
