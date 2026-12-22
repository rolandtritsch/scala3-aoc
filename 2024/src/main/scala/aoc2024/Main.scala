package aoc2024

import zio.*

object Main extends ZIOAppDefault:

  // No days wired in yet; each day's block is inserted in ascending day order once solved.
  private val program: ZIO[Any, Nothing, Unit] = ZIO.unit

  def run: ZIO[Any, Any, Unit] = program
end Main
