package aoc2025.day05

/** A validated cafeteria database: fresh ranges plus available ingredient IDs. */
final case class Database(ranges: Seq[IngredientRange], available: Seq[Long])
