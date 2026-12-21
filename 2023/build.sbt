// scala3-aoc-2023 - Advent of Code 2023 solutions in Scala 3.
// Based on the scala3-aoc-2024 (Mill) blueprint, migrated to sbt.

ThisBuild / scalaVersion := "3.10.1"

// Required by sbt-scalafix semantic rules (see .scalafix.conf).
ThisBuild / semanticdbEnabled := true
ThisBuild / scalafixDependencies += "com.github.xuwei-k" %% "scalafix-rules" % "0.6.32"

lazy val root = (project in file(".")).settings(
  name := "scala3-aoc-2023",
  // Main's for-comprehension over every day's effectful input exceeds the compiler's default
  // recursion fuel; raise the limit so adding days does not overflow the typer.
  scalacOptions ++=
    Seq("-Xmax-fuel", "10000", "-Wunused:imports", "-Werror", "-deprecation", "-Wvalue-discard"),
  libraryDependencies ++= Seq(
    "org.scala-lang.modules" %% "scala-parallel-collections" % "1.3.0",
    "org.scala-lang.modules" %% "scala-collection-contrib" % "0.4.0",
    "dev.zio" %% "zio" % "2.1.28",
    "dev.zio" %% "zio-test" % "2.1.28" % Test,
    "dev.zio" %% "zio-test-sbt" % "2.1.28" % Test,
  ),
  // Note: `com.eed3si9n.eval` (scala toolbox) from the 2024 blueprint is
  // intentionally dropped: it was only used by Day24 and pins artifacts
  // to an old Scala minor version.
  testFrameworks += new TestFramework("zio.test.sbt.ZTestFramework"),
  Test / fork := true,
  Test / javaOptions ++= Seq("-Xss1G", "-Xmx10G"),
)
