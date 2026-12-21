package aoc2021.day24

import zio.*
import zio.test.*

object Day24Test extends ZIOSpecDefault:

  private val negateExample = """inp x
                                |mul x -1""".stripMargin

  private val tripleExample = """inp z
                                |inp x
                                |mul z 3
                                |eql z x""".stripMargin

  private val binaryExample = """inp w
                                |add z w
                                |mod z 2
                                |div w 2
                                |add y w
                                |mod y 2
                                |div w 2
                                |add x w
                                |mod x 2
                                |div w 2
                                |mod w 2""".stripMargin

  /** A two-block push/pop program in the shape MONAD uses: block 1 pushes `26 * z + digit`, block 2
    * pops and accepts only when its digit matches the pushed one.
    */
  private val pushPopExample = """inp w
                                 |mul x 0
                                 |add x z
                                 |mod x 26
                                 |div z 1
                                 |add x 10
                                 |eql x w
                                 |eql x 0
                                 |mul y 0
                                 |add y 25
                                 |mul y x
                                 |add y 1
                                 |mul z y
                                 |mul y 0
                                 |add y w
                                 |add y 0
                                 |mul y x
                                 |add z y
                                 |inp w
                                 |mul x 0
                                 |add x z
                                 |mod x 26
                                 |div z 26
                                 |add x 0
                                 |eql x w
                                 |eql x 0
                                 |mul y 0
                                 |add y 25
                                 |mul y x
                                 |add y 1
                                 |mul z y
                                 |mul y 0
                                 |add y w
                                 |add y 0
                                 |mul y x
                                 |add z y""".stripMargin

  def spec: Spec[Any, Any] = suite("Day24")(
    test("parse negates an input"):
      for
        program <- ZIO.fromEither(parse("test", negateExample))
        result <- ZIO.fromEither(runProgram(program, Seq(7L)))
      yield assertTrue(result.x == -7L, result.z == 0L)
    ,
    test("parse sets z when the second input is three times the first"):
      for
        program <- ZIO.fromEither(parse("test", tripleExample))
        matches <- ZIO.fromEither(runProgram(program, Seq(2L, 6L)))
        misses <- ZIO.fromEither(runProgram(program, Seq(2L, 5L)))
      yield assertTrue(matches.z == 1L, misses.z == 0L)
    ,
    test("parse unpacks the low bits of one input"):
      for
        program <- ZIO.fromEither(parse("test", binaryExample))
        result <- ZIO.fromEither(runProgram(program, Seq(6L)))
      yield assertTrue(result == State(0L, 1L, 1L, 0L))
    ,
    test("parse accepts surrounding spaces and blank lines"):
      assertTrue(parse("test", s"  $negateExample\n\n").isRight)
    ,
    test("parse rejects an unknown instruction"):
      assertTrue(parse("test", "inp w\nfrob w 1").isLeft)
    ,
    test("parse rejects a missing operands count"):
      assertTrue(parse("test", "inp w\nadd x").isLeft)
    ,
    test("parse rejects an unknown register"):
      assertTrue(parse("test", "inp q").isLeft)
    ,
    test("parse rejects a non-integer operand"):
      assertTrue(parse("test", "inp w\nadd x y2").isLeft)
    ,
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects instructions before the first inp"):
      assertTrue(parse("test", "add x 1\ninp w").isLeft)
    ,
    test("analysis rejects a program whose z depends on an inherited register"):
      for program <- ZIO.fromEither(parse("test", "inp w\nadd z x"))
      yield assertTrue(findModelNumber(program, descending = true).isLeft)
    ,
    test("analysis accepts a block that zeroes the register it inherits"):
      for
        program <- ZIO.fromEither(parse("test", "inp w\nmul x 0\nadd z x"))
        found <- ZIO.fromEither(findModelNumber(program, descending = true))
      yield assertTrue(found == Some(9L))
    ,
    test("push/pop example accepts equal digits and picks the largest"):
      for
        program <- ZIO.fromEither(parse("test", pushPopExample))
        largest <- ZIO.fromEither(findModelNumber(program, descending = true))
        smallest <- ZIO.fromEither(findModelNumber(program, descending = false))
      yield assertTrue(largest == Some(99L), smallest == Some(11L))
    ,
    test("push/pop example rejects unequal digits"):
      for
        program <- ZIO.fromEither(parse("test", pushPopExample))
        result <- ZIO.fromEither(runProgram(program, Seq(4L, 5L)))
      yield assertTrue(result.z != 0L)
    ,
    test("real input: part1"):
      for input <- readFile("inputs/Day24.txt")
      yield assertTrue(part1(input) == Right(59996912981939L))
    ,
    test("real input: the largest model number leaves z at zero"):
      for
        input <- readFile("inputs/Day24.txt")
        result <- ZIO.fromEither(
          runProgram(input, Seq(5L, 9L, 9L, 9L, 6L, 9L, 1L, 2L, 9L, 8L, 1L, 9L, 3L, 9L))
        )
      yield assertTrue(result.z == 0L)
    ,
    test("real input: part2"):
      for input <- readFile("inputs/Day24.txt")
      yield assertTrue(part2(input) == Right(17241911811915L))
    ,
    test("real input: the smallest model number leaves z at zero"):
      for
        input <- readFile("inputs/Day24.txt")
        result <- ZIO.fromEither(
          runProgram(input, Seq(1L, 7L, 2L, 4L, 1L, 9L, 1L, 1L, 8L, 1L, 1L, 9L, 1L, 5L))
        )
      yield assertTrue(result.z == 0L),
  )
  end spec

end Day24Test
