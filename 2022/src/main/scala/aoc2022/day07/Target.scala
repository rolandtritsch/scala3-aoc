package aoc2022.day07

/** Where a `cd` command moves the current directory. */
enum Target:
  case Root
  case Parent
  case Child(name: DirName)
