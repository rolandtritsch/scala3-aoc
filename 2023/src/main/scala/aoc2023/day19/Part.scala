package aoc2023.day19

/** One part's four ratings. */
case class Part(x: Int, m: Int, a: Int, s: Int)

/** The rating for one category of a part. */
def rating(part: Part, category: Category): Int = category match
  case Category.X => part.x
  case Category.M => part.m
  case Category.A => part.a
  case Category.S => part.s

/** The sum of all four ratings of a part. */
def partTotal(part: Part): Long = part.x.toLong + part.m.toLong + part.a.toLong + part.s.toLong
