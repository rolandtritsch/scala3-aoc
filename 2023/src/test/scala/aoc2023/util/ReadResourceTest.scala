package aoc2023.util

import zio.*
import zio.test.*

object ReadResourceTest extends ZIOSpecDefault:

  private def parse(filename: String, input: String): Either[AocError, String] =
    if input.trim.isEmpty then Left(AocError.ParseError(filename, "empty input"))
    else Right(input.trim)

  def spec: Spec[Any, Any] = suite("ReadResource")(
    test("reads and parses a classpath resource"):
      readResource("inputs/Smoke.txt")(parse).map(result => assertTrue(result == "hello"))
    ,
    test("returns a typed parse error"):
      readResource("inputs/Empty.txt")(parse).either.map(result =>
        assertTrue(result == Left(AocError.ParseError("inputs/Empty.txt", "empty input")))
      ),
  )
  end spec

end ReadResourceTest
