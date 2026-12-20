package aoc2019.day18

import aoc2019.util.AocError
import zio.test.*

object Day18Test extends ZIOSpecDefault:

  def spec: Spec[Any, AocError] = suite("Day18")(
    test("parse example map") {
      val input = """#########
#b.A.@.a#
#########"""
      val parsed = parse("test", input)
      assertTrue(parsed.isRight)
    },
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("small example: 8 steps") {
      val input = """#########
#b.A.@.a#
#########"""
      val data = parse("test", input).toOption.get
      assertTrue(part1(data) == 8)
    },
    test("medium example: 86 steps") {
      val input = """########################
#f.D.E.e.C.b.A.@.a.B.c.#
######################.#
#d.....................#
########################"""
      val data = parse("test", input).toOption.get
      assertTrue(part1(data) == 86)
    },
    test("example 3: 132 steps") {
      val input = """########################
#...............b.C.D.f#
#.######################
#.....@.a.B.c.d.A.e.F.g#
########################"""
      val data = parse("test", input).toOption.get
      assertTrue(part1(data) == 132)
    },
    test("example 4: 136 steps") {
      val input = """#################
#i.G..c...e..H.p#
########.########
#j.A..b...f..D.o#
########@########
#k.E..a...g..B.n#
########.########
#l.F..d...h..C.m#
#################"""
      val data = parse("test", input).toOption.get
      assertTrue(part1(data) == 136)
    },
    test("example 5: 81 steps") {
      val input = """########################
#@..............ac.GI.b#
###d#e#f################
###A#B#C################
###g#h#i################
########################"""
      val data = parse("test", input).toOption.get
      assertTrue(part1(data) == 81)
    },
    test("part2 example 1: 8 steps") {
      val input = """#######
#a.#Cd#
##...##
##.@.##
##...##
#cB#Ab#
#######"""
      val data = parse("test", input).toOption.get
      assertTrue(part2(data) == 8)
    },
    test("part2 example 2: 24 steps") {
      val input = """###############
#d.ABC.#.....a#
######@#@######
###############
######@#@######
#b.....#.....c#
###############"""
      val data = parse("test", input).toOption.get
      assertTrue(part2(data) == 24)
    },
    test("part2 example 3: 32 steps") {
      val input = """#############
#DcBa.#.GhKl#
#.###@#@#I###
#e#d#####j#k#
###C#@#@###J#
#fEbA.#.FgHi#
#############"""
      val data = parse("test", input).toOption.get
      assertTrue(part2(data) == 32)
    },
    test("part2 example 4: 72 steps") {
      val input = """#############
#g#f.D#..h#l#
#F###e#E###.#
#dCba@#@BcIJ#
#############
#nK.L@#@G...#
#M###N#H###.#
#o#m..#i#jk.#
#############"""
      val data = parse("test", input).toOption.get
      assertTrue(part2(data) == 72)
    },
    test("real input: solve") {
      for
        data <- readFile("inputs/Day18.txt")
        result1 = part1(data)
        result2 = part2(data)
      yield
        println(s"Day18 part1 answer: $result1")
        println(s"Day18 part2 answer: $result2")
        assertTrue(result1 > 0 && result2 > 0)
    },
  )
  end spec

end Day18Test
