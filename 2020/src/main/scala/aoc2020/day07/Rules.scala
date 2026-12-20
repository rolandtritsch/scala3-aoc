package aoc2020.day07

/** Index the validated rules by bag color. */
def rulesByColor(input: Input): Map[BagColor, Seq[BagCount]] = input.rules
  .map(rule => rule.color -> rule.contents).toMap
