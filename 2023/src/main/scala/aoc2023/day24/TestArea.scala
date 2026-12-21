package aoc2023.day24

/** Inclusive bounds of the XY test area used to count path intersections. */
final case class TestArea(min: Long, max: Long)

/** The full-size XY test area from the puzzle statement. */
val defaultTestArea: TestArea = TestArea(200000000000000L, 400000000000000L)
