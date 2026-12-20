package aoc2019.day13

import zio.*
import zio.test.*

object Day13Test extends ZIOSpecDefault:

  def spec: Spec[TestEnvironment, Any] = suite("Day13")(
    test("part1 counts zero blocks when no block tiles") {
      // Output a wall (1) and a ball (4), no blocks
      // Using immediate mode: 104,x outputs x
      val program = Memory(
        104L, 1L, // output x=1
        104L, 2L, // output y=2
        104L, 3L, // output tile_id=3 (paddle)
        104L, 6L, // output x=6
        104L, 5L, // output y=5
        104L, 4L, // output tile_id=4 (ball)
        99L, // halt
      )
      val input = Input(program)
      assertTrue(part1(input) == 0)
    },
    test("part1 counts one block tile") {
      // Output a block tile at (0,0)
      val program = Memory(
        104L, 0L, // output x=0
        104L, 0L, // output y=0
        104L, 2L, // output tile_id=2 (block)
        99L, // halt
      )
      val input = Input(program)
      assertTrue(part1(input) == 1)
    },
    test("part1 counts only block tiles among mixed tiles") {
      // Output several triples: wall, block, paddle, block, ball
      val program = Memory(
        104L, 0L, 104L, 0L, 104L, 1L, // (0,0) = wall
        104L, 1L, 104L, 0L, 104L, 2L, // (1,0) = block
        104L, 2L, 104L, 0L, 104L, 3L, // (2,0) = paddle
        104L, 3L, 104L, 0L, 104L, 2L, // (3,0) = block
        104L, 4L, 104L, 0L, 104L, 4L, // (4,0) = ball
        99L,
      )
      val input = Input(program)
      assertTrue(part1(input) == 2) // two block tiles
    },
  )
  end spec

end Day13Test
