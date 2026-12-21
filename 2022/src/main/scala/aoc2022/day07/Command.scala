package aoc2022.day07

/** One `$` command with its argument resolved to a domain target. */
private[day07] enum Command:
  case List
  case Change(target: Target)
end Command
