package aoc2021.day23

import zio.test.*

object Day23Test extends ZIOSpecDefault:

  private val example = """#############
                          |#...........#
                          |###B#C#B#D###
                          |  #A#D#C#A#
                          |  #########""".stripMargin

  def spec: Spec[Any, Any] = suite("Day23")(
    test("parse accepts the official example"):
      val parsed = parse("test", example)
      assertTrue(
        parsed.map(_.rooms) == Right(Vector(
          Room(Vector(Some(Species.Bronze), Some(Species.Amber))),
          Room(Vector(Some(Species.Copper), Some(Species.Desert))),
          Room(Vector(Some(Species.Bronze), Some(Species.Copper))),
          Room(Vector(Some(Species.Desert), Some(Species.Amber))),
        ))
      )
    ,
    test("parse accepts a trailing newline"):
      assertTrue(parse("test", s"$example\n").isRight)
    ,
    test("parse rejects empty input"):
      assertTrue(parse("test", "   \n\n").isLeft)
    ,
    test("parse rejects a hallway that is not empty"):
      assertTrue(parse("test", example.replace("#...........#", "#.....A.....#")).isLeft)
    ,
    test("parse rejects a malformed wall line"):
      assertTrue(parse("test", example.replace("###B#C#B#D###", "##B#C#B#D####")).isLeft)
    ,
    test("parse rejects an unexpected cell"):
      assertTrue(parse("test", example.replace("###B#C#B#D###", "###E#C#B#D###")).isLeft)
    ,
    test("parse rejects incorrect species counts"):
      assertTrue(parse("test", example.replace("###B#C#B#D###", "###B#B#B#D###")).isLeft)
    ,
    test("part1 matches the official example"):
      assertTrue(parse("test", example).flatMap(part1) == Right(12521L))
    ,
    test("part2 matches the official example"):
      assertTrue(parse("test", example).flatMap(part2) == Right(44169L))
    ,
    test("real input: part1"):
      for
        input <- readFile("inputs/Day23.txt")
        result = part1(input)
      yield assertTrue(result == Right(16489L))
    ,
    test("real input: part2"):
      for
        input <- readFile("inputs/Day23.txt")
        result = part2(input)
      yield assertTrue(result == Right(43413L)),
  )
  end spec

end Day23Test
