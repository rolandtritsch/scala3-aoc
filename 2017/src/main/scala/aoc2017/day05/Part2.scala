package aoc2017.day05

def part2(input: Input): Int =
  val offsets = input.offsets.map(_.value).toArray
  val n = offsets.length

  @scala.annotation.tailrec
  def loop(pos: Int, steps: Int): Int =
    if pos < 0 || pos >= n then steps
    else
      val jump = offsets(pos)
      offsets(pos) = if jump >= 3 then jump - 1 else jump + 1
      loop(pos + jump, steps + 1)
  end loop

  loop(0, 0)

end part2
