package aoc2017.day17

/** The number of insertions the spinlock performs; its last write is this value. */
private val insertions = 2017

/** The value immediately after the last inserted value once the spinlock is complete. */
def part1(input: Input): Int =
  val (buffer, _) = (1 to insertions).foldLeft((Vector(0), 0)) { case ((buf, current), value) =>
    val insertAt = (current + input.stepCount) % buf.size + 1
    (buf.take(insertAt) ++ (value +: buf.drop(insertAt)), insertAt)
  }
  val position = buffer.indexOf(insertions)
  buffer((position + 1) % buffer.size)

end part1
