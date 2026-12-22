package aoc2023.day17

import zio.test.*

object Day17Test extends ZIOSpecDefault:

  private val example: String = """2413432311323
                                  |3215453535623
                                  |3255245654254
                                  |3446585845452
                                  |4546657867536
                                  |1438598798454
                                  |4457876987766
                                  |3637877979653
                                  |4654967986887
                                  |4564679986453
                                  |1224686865563
                                  |2546548887735
                                  |4322674655533""".stripMargin

  private def parsed(input: String): Option[HeatMap] = parse("test", input).toOption

  def spec: Spec[Any, Any] = suite("Day17")(
    test("parse reads the official example"):
      assertTrue(parsed(example).exists(heatMap =>
        heatMap.rows == 13 && heatMap.columns == 13 && lossAt(heatMap, Position(0, 0)) == Some(2) &&
          lossAt(heatMap, Position(0, 1)) == Some(4) && lossAt(heatMap, Position(12, 12)) == Some(3)
      ))
    ,
    test("parse reads every example block"):
      assertTrue(parsed(example).exists(heatMap =>
        heatMap.rows * heatMap.columns == 169 &&
          heatMap.losses.values.forall(loss => loss >= 0 && loss <= 9)
      ))
    ,
    test("parse accepts a trailing newline"):
      assertTrue(parse("test", s"$example\n").isRight)
    ,
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects ragged rows"):
      assertTrue(parse("test", "12\n1").isLeft)
    ,
    test("parse rejects an empty row"):
      assertTrue(parse("test", "\n12").isLeft)
    ,
    test("parse rejects a non-digit character"):
      assertTrue(parse("test", "12\n1X").isLeft)
    ,
    test("starting crucibles leave the top-left block"):
      assertTrue(parsed(example).exists(heatMap =>
        startingCrucibles(heatMap).toSet == Set(
          Crucible(Position(0, 1), Direction.Right, 1),
          Crucible(Position(1, 0), Direction.Down, 1),
        )
      ))
    ,
    test("a crucible may turn but not reverse or run four blocks straight"):
      val heatMap = parsed(example)
      assertTrue(heatMap.exists(map =>
        val straight = Crucible(Position(1, 4), Direction.Down, 2)
        nextCrucibles(map, standardRules, straight).map { case (next, _) => next.heading } ==
          Seq(Direction.Down, Direction.Right, Direction.Left) &&
          nextCrucibles(map, standardRules, Crucible(Position(3, 4), Direction.Down, 3)).map {
            case (next, _) => next.heading
          } == Seq(Direction.Right, Direction.Left)
      ))
    ,
    test("a crucible cannot leave the map"):
      val heatMap = parsed(example)
      assertTrue(heatMap.exists(map =>
        nextCrucibles(map, standardRules, Crucible(Position(0, 0), Direction.Up, 1))
          .map { case (next, _) => next.position } == Seq(Position(0, 1)) &&
          nextCrucibles(map, standardRules, Crucible(Position(0, 4), Direction.Left, 1)).exists {
            case (next, _) => next.position == Position(0, 3)
          }
      ))
    ,
    test("part1 matches the official example"):
      assertTrue(parsed(example).flatMap(part1) == Some(102))
    ,
    test("an ultra crucible must run four blocks straight before turning"):
      val heatMap = parsed(example)
      assertTrue(heatMap.exists(map =>
        nextCrucibles(map, ultraCrucibleRules, Crucible(Position(4, 4), Direction.Right, 1))
          .map { case (next, _) => next.heading } == Seq(Direction.Right) &&
          nextCrucibles(map, ultraCrucibleRules, Crucible(Position(4, 4), Direction.Right, 3))
            .map { case (next, _) => next.heading } == Seq(Direction.Right) &&
          nextCrucibles(map, ultraCrucibleRules, Crucible(Position(4, 4), Direction.Right, 4)).map {
            case (next, _) => next.heading
          } == Seq(Direction.Right, Direction.Up, Direction.Down)
      ))
    ,
    test("an ultra crucible may not run eleven blocks straight"):
      val heatMap = parsed(example)
      assertTrue(heatMap.exists(map =>
        nextCrucibles(map, ultraCrucibleRules, Crucible(Position(4, 4), Direction.Right, 10))
          .map { case (next, _) => next.heading } == Seq(Direction.Up, Direction.Down)
      ))
    ,
    test("part2 matches the official example"):
      assertTrue(parsed(example).flatMap(part2) == Some(94))
    ,
    test("part2 matches the second official example"):
      val secondExample = """111111111111
                            |999999999991
                            |999999999991
                            |999999999991
                            |999999999991""".stripMargin
      assertTrue(parsed(secondExample).flatMap(part2) == Some(71))
    ,
    test("real input: part1"):
      for
        heatMap <- readFile("inputs/Day17.txt")
        result = part1(heatMap)
      yield assertTrue(result == Some(1023))
    ,
    test("real input: part2"):
      for
        heatMap <- readFile("inputs/Day17.txt")
        result = part2(heatMap)
      yield assertTrue(result == Some(1165)),
  )
  end spec

end Day17Test
