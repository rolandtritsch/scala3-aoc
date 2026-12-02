package aoc2018.day14

import scala.annotation.tailrec
import scala.collection.mutable.ArrayBuffer

/** @return
  *   the number of recipes to the left of the first occurrence of the target score sequence.
  */
def part2(input: Input): Int =
  val target = input.target
  val targetSize = target.size

  // ArrayBuffer gives O(1) amortised append and O(1) indexed access for the millions of scores
  // built before the target sequence appears; an immutable Vector allocates on every append and
  // makes the search markedly slower. The buffer is a val holding a mutable collection, not a var.
  val scores = ArrayBuffer(3, 7)

  @tailrec
  def loop(elf1: Int, elf2: Int, checkFrom: Int, checkTo: Int): Int =
    if checkFrom > checkTo then
      val oldSize = scores.size
      val newScores = scores(elf1) + scores(elf2) match
        case sum if sum >= 10 => Vector(sum / 10, sum % 10)
        case sum              => Vector(sum % 10)
      newScores.foreach(score => appendScore(scores, score))
      val newSize = scores.size
      val next1 = (elf1 + 1 + scores(elf1)) % newSize
      val next2 = (elf2 + 1 + scores(elf2)) % newSize
      loop(next1, next2, 0 max (oldSize - targetSize + 1), newSize - targetSize)
    else if matchesAt(scores, checkFrom, target) then checkFrom
    else loop(elf1, elf2, checkFrom + 1, checkTo)
  end loop

  loop(0, 1, 0, -1)
end part2

private def appendScore(scores: ArrayBuffer[Int], score: Int): Unit = scores.addOne(score)

private def matchesAt(scores: ArrayBuffer[Int], start: Int, target: Seq[Int]): Boolean = target
  .indices.forall(i => scores(start + i) == target(i))
