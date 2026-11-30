package aoc2017.day09

import zio.test.*

object Day09Test extends ZIOSpecDefault:

  private val part1Answer = 10800

  def spec: Spec[Any, Any] = suite("Day09")(
    test("parse - rejects empty input"):
      assertTrue(parse("sample", "").isLeft)
    ,
    test("parse - accepts valid stream"):
      val result = parse("sample", "{}")
      assertTrue(result.isRight && result.toOption.get.chars.map(_.value) == Seq('{', '}'))
    ,
    test("part1 - example {}"):
      assertTrue(part1(Input(Seq('{', '}').map(StreamChar(_).toOption.get))) == 1)
    ,
    test("part1 - example {{{}}}"):
      assertTrue(
        part1(Input(Seq('{', '{', '{', '}', '}', '}').map(StreamChar(_).toOption.get))) == 6
      )
    ,
    test("part1 - example {{},{}}"):
      assertTrue(
        part1(Input(Seq('{', '{', '}', ',', '{', '}', '}').map(StreamChar(_).toOption.get))) == 5
      )
    ,
    test("part1 - example {{{},{},{{}}}}"):
      assertTrue(part1(Input("{{{},{},{{}}}}".map(StreamChar(_).toOption.get))) == 16)
    ,
    test("part1 - example {<a>,<a>,<a>,<a>}"):
      assertTrue(part1(Input("{<a>,<a>,<a>,<a>}".map(StreamChar(_).toOption.get))) == 1)
    ,
    test("part1 - example {{<ab>},{<ab>},{<ab>},{<ab>}}"):
      assertTrue(part1(Input("{{<ab>},{<ab>},{<ab>},{<ab>}}".map(StreamChar(_).toOption.get))) == 9)
    ,
    test("part1 - example {{<!!>},{<!!>},{<!!>},{<!!>}}"):
      assertTrue(part1(Input("{{<!!>},{<!!>},{<!!>},{<!!>}}".map(StreamChar(_).toOption.get))) == 9)
    ,
    test("part1 - example {{<a!>},{<a!>},{<a!>},{<ab>}}"):
      assertTrue(part1(Input("{{<a!>},{<a!>},{<a!>},{<ab>}}".map(StreamChar(_).toOption.get))) == 3)
    ,
    test("part1 - real input"):
      readFile("inputs/Day09.txt").map(input => assertTrue(part1(input) == part1Answer)),
  )
  end spec

end Day09Test
