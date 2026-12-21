package aoc2022.day22

import zio.test.*

object Day22Test extends ZIOSpecDefault:

  private val exampleMap = """|        ...#
                              |        .#..
                              |        #...
                              |        ....
                              |...#.......#
                              |........#...
                              |..#....#....
                              |..........#.
                              |        ...#....
                              |        .....#..
                              |        .#......
                              |        ......#.""".stripMargin

  private val examplePath = "10R5L5R10L4R5L5"

  private val exampleInput = s"$exampleMap\n\n$examplePath"

  private def parsed(input: String): Option[Input] = parse("test", input).toOption

  def spec: Spec[Any, Any] = suite("Day22")(
    test("parse reads the official example board and start"):
      assertTrue(parsed(exampleInput).exists(input =>
        input.board.start == Position(0, 8) && input.board.tiles.get(Position(0, 8))
          .contains(Tile.Open) && input.board.tiles.get(Position(0, 11)).contains(Tile.Wall) &&
          !input.board.tiles.contains(Position(0, 0))
      ))
    ,
    test("parse reads the official example path"):
      assertTrue(parsed(exampleInput).exists(
        _.path == Seq(
          Instruction.Move(10),
          Instruction.Turn(TurnDirection.Right),
          Instruction.Move(5),
          Instruction.Turn(TurnDirection.Left),
          Instruction.Move(5),
          Instruction.Turn(TurnDirection.Right),
          Instruction.Move(10),
          Instruction.Turn(TurnDirection.Left),
          Instruction.Move(4),
          Instruction.Turn(TurnDirection.Right),
          Instruction.Move(5),
          Instruction.Turn(TurnDirection.Left),
          Instruction.Move(5),
        )
      ))
    ,
    test("parse accepts a trailing newline"):
      assertTrue(parse("test", s"$exampleInput\n").isRight)
    ,
    test("parse rejects a missing separator"):
      assertTrue(parse("test", s"$exampleMap\n$examplePath").isLeft)
    ,
    test("parse rejects a blank line inside the map region"):
      assertTrue(parse("test", "...#\n\n\n...#\n\n1").isLeft)
    ,
    test("parse rejects an invalid board character"):
      assertTrue(parse("test", "...x\n\n1").isLeft)
    ,
    test("parse rejects an invalid path character"):
      assertTrue(parse("test", "...#\n\n10X5").isLeft)
    ,
    test("parse rejects an empty path"):
      assertTrue(parse("test", "...#\n\n").isLeft)
    ,
    test("parse rejects multiple path lines"):
      assertTrue(parse("test", "...#\n\n1R2\n3R4").isLeft)
    ,
    test("parse rejects a top row with no open tile"):
      assertTrue(parse("test", "###\n\n1").isLeft)
    ,
    test("parse folds the official example into six 4x4 faces"):
      assertTrue(parsed(exampleInput).exists(input =>
        input.cube.faceSize == 4 && input.cube.faces.size == 6 && input.cube.blockByNormal.size == 6
      ))
    ,
    test("parse rejects a board that is not six square faces"):
      assertTrue(parse("test", ".##\n\n1").isLeft)
    ,
    test("part1 matches the official example"):
      assertTrue(parsed(exampleInput).map(part1) == Some(6032))
    ,
    test("part2 matches the official example"):
      assertTrue(parsed(exampleInput).flatMap(input => part2(input).toOption) == Some(5031))
    ,
    test("real input: part1"):
      for input <- readFile("inputs/Day22.txt") yield assertTrue(part1(input) == 29408)
    ,
    test("real input: part2"):
      for input <- readFile("inputs/Day22.txt") yield assertTrue(part2(input) == Right(115311)),
  )
  end spec

end Day22Test
