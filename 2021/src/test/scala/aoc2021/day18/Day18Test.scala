package aoc2021.day18

import zio.test.*

object Day18Test extends ZIOSpecDefault:

  private def magnitudeOf(line: String): Option[Long] = parse("test", line).toOption
    .flatMap(numbers => if numbers.length == 1 then numbers.headOption.map(magnitude) else None)

  private val tenNumberExample = """[[[0,[4,5]],[0,0]],[[[4,5],[2,6]],[9,5]]]
                                   |[7,[[[3,7],[4,3]],[[6,3],[8,8]]]]
                                   |[[2,[[0,8],[3,4]]],[[[6,7],1],[7,[1,6]]]]
                                   |[[[[2,4],7],[6,[0,5]]],[[[6,8],[2,8]],[[2,1],[4,5]]]]
                                   |[7,[5,[[3,8],[1,4]]]]
                                   |[[2,[2,2]],[8,[8,1]]]
                                   |[2,9]
                                   |[1,[[[9,3],9],[[9,0],[0,7]]]]
                                   |[[[5,[7,4]],7],1]
                                   |[[[[4,2],2],6],[8,7]]""".stripMargin

  private val homeworkExample = """[[[0,[5,8]],[[1,7],[9,6]]],[[4,[1,2]],[[1,4],2]]]
                                  |[[[5,[2,8]],4],[5,[[9,9],0]]]
                                  |[6,[[[6,2],[5,6]],[[7,6],[4,7]]]]
                                  |[[[6,[0,7]],[0,9]],[4,[9,[9,0]]]]
                                  |[[[7,[6,4]],[3,[1,3]]],[[[5,5],1],9]]
                                  |[[6,[[7,3],[3,2]]],[[[3,8],[5,7]],4]]
                                  |[[[[5,4],[7,7]],8],[[8,3],8]]
                                  |[[9,3],[[9,9],[6,[4,9]]]]
                                  |[[2,[[7,7],7]],[[5,8],[[9,3],[0,2]]]]
                                  |[[[[5,2],5],[8,[3,7]]],[[5,[7,5]],[4,4]]]""".stripMargin

  def spec: Spec[Any, Any] = suite("Day18")(
    test("parse accepts the official example and ignores blank lines"):
      val parsed = parse("test", "\n[[[0,[5,8]],[[1,7],[9,6]]],[[4,[1,2]],[[1,4],2]]]\n\n")
      assertTrue(parsed.map(_.length) == Right(1))
    ,
    test("parse rejects empty input")(assertTrue(parse("test", "  \n").isLeft)),
    test("parse rejects an unterminated pair")(assertTrue(parse("test", "[1,2").isLeft)),
    test("parse rejects a missing comma")(assertTrue(parse("test", "[1 2]").isLeft)),
    test("parse rejects trailing input")(assertTrue(parse("test", "[1,2]x").isLeft)),
    test("magnitude matches the single-number examples"):
      val examples = Seq(
        ("[9,1]", 29L),
        ("[1,9]", 21L),
        ("[[9,1],[1,9]]", 129L),
        ("[[1,2],[[3,4],5]]", 143L),
        ("[[[[0,7],4],[[7,8],[6,0]]],[8,1]]", 1384L),
        ("[[[[8,7],[7,7]],[[8,6],[7,7]]],[[[0,7],[6,6]],[8,7]]]", 3488L),
      )
      assertTrue(examples.forall { case (line, expected) => magnitudeOf(line) == Some(expected) })
    ,
    test("part1 matches the short addition examples"):
      val four = "[1,1]\n[2,2]\n[3,3]\n[4,4]"
      val five = s"$four\n[5,5]"
      val six = s"$five\n[6,6]"
      assertTrue(
        parse("test", four).flatMap(part1) == Right(445L),
        parse("test", five).flatMap(part1) == Right(791L),
        parse("test", six).flatMap(part1) == Right(1137L),
      )
    ,
    test("part1 matches the ten-number example"):
      assertTrue(parse("test", tenNumberExample).flatMap(part1) == Right(3488L))
    ,
    test("part1 matches the homework example"):
      assertTrue(parse("test", homeworkExample).flatMap(part1) == Right(4140L))
    ,
    test("part1 rejects an empty input sequence")(assertTrue(part1(Seq.empty).isLeft)),
    test("part2 matches the homework example"):
      assertTrue(parse("test", homeworkExample).flatMap(part2) == Right(3993L))
    ,
    test("part2 rejects fewer than two numbers"):
      assertTrue(parse("test", "[1,1]").flatMap(part2).isLeft, part2(Seq.empty).isLeft)
    ,
    test("real input: part1"):
      for
        input <- readFile("inputs/Day18.txt")
        result <- zio.ZIO.fromEither(part1(input))
      yield assertTrue(result == 3763L)
    ,
    test("real input: part2"):
      for
        input <- readFile("inputs/Day18.txt")
        result <- zio.ZIO.fromEither(part2(input))
      yield assertTrue(result == 4664L),
  )
  end spec

end Day18Test
