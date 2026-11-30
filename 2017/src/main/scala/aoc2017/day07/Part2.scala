package aoc2017.day07

def part2(input: Input): Int =
  val programsByName = input.programs.map(p => p.name -> p).toMap

  def totalWeight(name: String): Int =
    val program = programsByName(name)
    val childrenWeight = program.children.map(totalWeight).sum
    program.weight + childrenWeight

  def findImbalance(name: String): Option[(String, Int, Int)] =
    val program = programsByName(name)
    if program.children.isEmpty then None
    else
      val childWeights = program.children.map(c => c -> totalWeight(c)).toMap
      val weights = childWeights.values.toSeq
      if weights.distinct.length == 1 then None
      else
        val (correctWeight, wrongWeight) =
          if weights.count(_ == weights.head) > 1 then
            (weights.head, weights.find(_ != weights.head).get)
          else (weights.tail.head, weights.head)
        val wrongChild = childWeights.find(_._2 == wrongWeight).get._1
        findImbalance(wrongChild).orElse {
          val correctTotalWeight = programsByName(wrongChild).weight + (correctWeight - wrongWeight)
          Some((wrongChild, programsByName(wrongChild).weight, correctTotalWeight))
        }
    end if
  end findImbalance

  val bottomProgram = part1(input)
  findImbalance(bottomProgram).map(_._3).getOrElse(-1)
end part2
