package aoc2020.day07

/** Count every individual bag required inside a single shiny gold bag. */
def part2(input: Input): Long =
  val contentsByColor = rulesByColor(input)

  def countBags(color: BagColor): Long = contentsByColor.getOrElse(color, Seq.empty)
    .map(item => item.count.toLong * (1 + countBags(item.bag))).sum

  countBags(shinyGold)
end part2
