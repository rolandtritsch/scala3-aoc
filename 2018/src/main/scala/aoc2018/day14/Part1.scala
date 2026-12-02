package aoc2018.day14

import scala.annotation.tailrec

/** @return the ten recipe scores immediately after the first `recipeCount` recipes, as digits. */
def part1(input: Input): String =
  val target = input.recipeCount + 10

  // Vector gives effectively O(1) amortised append and O(log32 n) indexed access, both of which
  // the scoreboard's append-then-index loop needs; a linear Seq would make indexing quadratic.
  @tailrec
  def loop(scores: Vector[Int], elf1: Int, elf2: Int): Vector[Int] =
    if scores.size >= target then scores
    else
      val combined = scores(elf1) + scores(elf2)
      val appended =
        if combined >= 10 then scores :+ (combined / 10) :+ (combined % 10)
        else scores :+ (combined % 10)
      val next1 = (elf1 + 1 + scores(elf1)) % appended.size
      val next2 = (elf2 + 1 + scores(elf2)) % appended.size
      loop(appended, next1, next2)
  end loop

  loop(Vector(3, 7), 0, 1).slice(input.recipeCount, target).mkString
end part1
