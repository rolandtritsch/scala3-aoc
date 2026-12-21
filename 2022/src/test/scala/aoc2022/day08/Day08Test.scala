package aoc2022.day08

import zio.test.*

object Day08Test extends ZIOSpecDefault:

  private val example = """30373
                          |25512
                          |65332
                          |33549
                          |35390""".stripMargin

  private val blockedCentre = """999
                                |919
                                |999""".stripMargin

  def spec: Spec[Any, Any] = suite("Day08")(
    test("parse reads the official example heights"):
      assertTrue(parse("test", example).toOption.exists { forest =>
        forest.rows == 5 && forest.columns == 5 && forest.heights.size == 25 &&
        heightAt(forest, Position(0, 0)).map(heightValue) == Some(3) &&
        heightAt(forest, Position(1, 1)).map(heightValue) == Some(5) &&
        heightAt(forest, Position(2, 2)).map(heightValue) == Some(3) &&
        heightAt(forest, Position(3, 2)).map(heightValue) == Some(5) &&
        heightAt(forest, Position(4, 4)).map(heightValue) == Some(0)
      })
    ,
    test("parse ignores a trailing newline"):
      assertTrue(
        parse("test", "12\n34\n").toOption.exists(forest => forest.rows == 2 && forest.columns == 2)
      )
    ,
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects ragged rows")(assertTrue(parse("test", "12\n345").isLeft)),
    test("parse rejects an empty row")(assertTrue(parse("test", "12\n\n34").isLeft)),
    test("parse rejects a non-digit height")(assertTrue(parse("test", "1x").isLeft)),
    test("parse rejects a negative height")(assertTrue(parse("test", "-1").isLeft)),
    test("contains checks the forest bounds"):
      for forest <- parse("test", example)
      yield assertTrue(
        contains(forest, Position(0, 0)),
        contains(forest, Position(4, 4)),
        !contains(forest, Position(-1, 0)),
        !contains(forest, Position(0, 5)),
      )
    ,
    test("heightsToward walks from the position to the edge, nearest first"):
      for forest <- parse("test", example)
      yield assertTrue(
        heightsToward(forest, Position(0, 2), Direction.Left).map(heightValue).toSeq == Seq(0, 3),
        heightsToward(forest, Position(2, 2), Direction.Right).map(heightValue).toSeq == Seq(3, 2),
        heightsToward(forest, Position(2, 0), Direction.Up).map(heightValue).toSeq == Seq(2, 3),
        heightsToward(forest, Position(0, 0), Direction.Left).toSeq.isEmpty,
      )
    ,
    test("part1 matches the official example"):
      assertTrue(parse("test", example).toOption.exists(forest => part1(forest) == 21))
    ,
    test("part1 counts every tree of a single row"):
      assertTrue(parse("test", "12").toOption.exists(forest => part1(forest) == 2))
    ,
    test("part1 hides an interior tree blocked on all four sides"):
      assertTrue(parse("test", blockedCentre).toOption.exists(forest => part1(forest) == 8))
    ,
    test("viewing distances match the official example"):
      assertTrue(parse("test", example).toOption.exists { forest =>
        heightAt(forest, Position(1, 2)).exists { height =>
          viewingDistance(forest, Position(1, 2), height, Direction.Up) == 1 &&
          viewingDistance(forest, Position(1, 2), height, Direction.Left) == 1 &&
          viewingDistance(forest, Position(1, 2), height, Direction.Right) == 2 &&
          viewingDistance(forest, Position(1, 2), height, Direction.Down) == 2 &&
          scenicScore(forest, Position(1, 2), height) == 4
        }
      })
    ,
    test("viewing distances count the blocking tree and stop there"):
      assertTrue(parse("test", example).toOption.exists { forest =>
        heightAt(forest, Position(3, 2)).exists { height =>
          viewingDistance(forest, Position(3, 2), height, Direction.Up) == 2 &&
          viewingDistance(forest, Position(3, 2), height, Direction.Left) == 2 &&
          viewingDistance(forest, Position(3, 2), height, Direction.Down) == 1 &&
          viewingDistance(forest, Position(3, 2), height, Direction.Right) == 2 &&
          scenicScore(forest, Position(3, 2), height) == 8
        }
      })
    ,
    test("part2 matches the official example"):
      assertTrue(parse("test", example).toOption.exists(forest => part2(forest) == 8))
    ,
    test("part2 scores a lone tree as zero"):
      assertTrue(parse("test", "5").toOption.exists(forest => part2(forest) == 0))
    ,
    test("real input: part1"):
      for
        forest <- readFile("inputs/Day08.txt")
        result = part1(forest)
      yield assertTrue(result == 1849)
    ,
    test("real input: part2"):
      for
        forest <- readFile("inputs/Day08.txt")
        result = part2(forest)
      yield assertTrue(result == 201600),
  )
  end spec

end Day08Test
