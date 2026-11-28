package aoc2016.day23

enum Value:
  case Literal(number: Int)
  case RegisterValue(register: Register)
