package aoc2023.day05

import zio.test.*

object Day05Test extends ZIOSpecDefault:

  private val example: String = """seeds: 79 14 55 13
                                  |
                                  |seed-to-soil map:
                                  |50 98 2
                                  |52 50 48
                                  |
                                  |soil-to-fertilizer map:
                                  |0 15 37
                                  |37 52 2
                                  |39 0 15
                                  |
                                  |fertilizer-to-water map:
                                  |49 53 8
                                  |0 11 42
                                  |42 0 7
                                  |57 7 4
                                  |
                                  |water-to-light map:
                                  |88 18 7
                                  |18 25 70
                                  |
                                  |light-to-temperature map:
                                  |45 77 23
                                  |81 45 19
                                  |68 64 13
                                  |
                                  |temperature-to-humidity map:
                                  |0 69 1
                                  |1 0 69
                                  |
                                  |humidity-to-location map:
                                  |60 56 37
                                  |56 93 4""".stripMargin

  private def parsed(input: String): Option[Almanac] = parse("test", input).toOption

  def spec: Spec[Any, Any] = suite("Day05")(
    test("parse reads the official example seeds and map chain"):
      assertTrue(parsed(example).exists(almanac =>
        almanac.seeds == Seq(79L, 14L, 55L, 13L) && almanac.maps.map(m => (m.from, m.to)) == Seq(
          (Category.Seed, Category.Soil),
          (Category.Soil, Category.Fertilizer),
          (Category.Fertilizer, Category.Water),
          (Category.Water, Category.Light),
          (Category.Light, Category.Temperature),
          (Category.Temperature, Category.Humidity),
          (Category.Humidity, Category.Location),
        )
      ))
    ,
    test("parse accepts a trailing newline"):
      assertTrue(parse("test", s"$example\n").isRight)
    ,
    test("parse reads the first map's ranges"):
      assertTrue(
        parsed(example).map(_.maps.head.ranges) ==
          Some(Seq(MappingRange(50, 98, 2), MappingRange(52, 50, 48)))
      )
    ,
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects a missing seeds line"):
      assertTrue(parse("test", "seed-to-soil map:\n50 98 2").isLeft)
    ,
    test("parse rejects two seeds lines"):
      assertTrue(parse("test", "seeds: 1\nseeds: 2").isLeft)
    ,
    test("parse rejects a non-numeric seed"):
      assertTrue(parse("test", "seeds: 1 x").isLeft)
    ,
    test("parse rejects a negative seed"):
      assertTrue(parse("test", "seeds: 1 -2").isLeft)
    ,
    test("parse rejects no seeds"):
      assertTrue(parse("test", "seeds:").isLeft)
    ,
    test("parse rejects a missing map section"):
      assertTrue(parse("test", "seeds: 1\n\nseed-to-soil map:\n50 98 2").isLeft)
    ,
    test("parse rejects a malformed map header"):
      assertTrue(parse("test", example.replace("seed-to-soil map:", "seed-to-soil")).isLeft)
    ,
    test("parse rejects an unknown category"):
      assertTrue(parse("test", example.replace("seed-to-soil map:", "seed-to-mud map:")).isLeft)
    ,
    test("parse rejects a range with two numbers"):
      assertTrue(parse("test", example.replace("50 98 2", "50 98")).isLeft)
    ,
    test("parse rejects a zero-length range"):
      assertTrue(parse("test", example.replace("50 98 2", "50 98 0")).isLeft)
    ,
    test("parse rejects a non-numeric range value"):
      assertTrue(parse("test", example.replace("50 98 2", "50 x 2")).isLeft)
    ,
    test("parse rejects negative range values"):
      assertTrue(parse("test", example.replace("50 98 2", "50 -98 2")).isLeft)
    ,
    test("parse rejects overlapping source ranges"):
      assertTrue(parse("test", example.replace("50 98 2", "50 98 4\n60 100 2")).isLeft)
    ,
    test("parse rejects a map with no ranges"):
      assertTrue(parse("test", example.replace("50 98 2\n52 50 48", "")).isLeft)
    ,
    test("parse rejects maps out of order"):
      assertTrue(
        parse("test", "seeds: 1\n\nsoil-to-fertilizer map:\n0 15 37\n\nseed-to-soil map:\n50 98 2")
          .isLeft
      )
    ,
    test("convert applies mapped and unmapped values"):
      val categoryMap = CategoryMap(
        Category.Seed,
        Category.Soil,
        Seq(MappingRange(50, 98, 2), MappingRange(52, 50, 48)),
      )
      assertTrue(
        convert(categoryMap, 98) == 50L && convert(categoryMap, 99) == 51L &&
          convert(categoryMap, 53) == 55L && convert(categoryMap, 49) == 49L
      )
    ,
    test("locationOf matches the official example seeds"):
      assertTrue(parsed(example).exists(almanac =>
        Seq(79L -> 82L, 14L -> 43L, 55L -> 86L, 13L -> 35L)
          .forall((seed, expected) => locationOf(almanac, seed) == expected)
      ))
    ,
    test("part1 matches the official example"):
      assertTrue(parsed(example).map(part1) == Some(35L))
    ,
    test("seedRanges pairs the official example seeds"):
      assertTrue(
        seedRanges(Seq(79L, 14L, 55L, 13L)) == Right(Seq(ValueRange(79, 93), ValueRange(55, 68)))
      )
    ,
    test("seedRanges rejects an odd seed count"):
      assertTrue(seedRanges(Seq(1L, 2L, 3L)).isLeft)
    ,
    test("seedRanges rejects a range that overflows"):
      assertTrue(seedRanges(Seq(1L, Long.MaxValue)).isLeft)
    ,
    test("part2 matches the official example"):
      assertTrue(parsed(example).flatMap(part2(_).toOption) == Some(46L))
    ,
    test("real input: part2"):
      for
        almanac <- readFile("inputs/Day05.txt")
        result = part2(almanac)
      yield assertTrue(result == Right(23738616L))
    ,
    test("real input: part1"):
      for
        almanac <- readFile("inputs/Day05.txt")
        result = part1(almanac)
      yield assertTrue(result == 107430936L),
  )
  end spec

end Day05Test
