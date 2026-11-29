package aoc2016.day25

enum Value:
  case Literal(number: Int)
  case RegisterValue(register: Register)
