// scala3-aoc-2020 - Advent of Code 2020 solutions in Scala 3.

ThisBuild / scalaVersion := "3.9.0"

// Required by sbt-scalafix semantic rules (see .scalafix.conf).
ThisBuild / semanticdbEnabled := true
ThisBuild / scalafixDependencies += "com.github.xuwei-k" %% "scalafix-rules" % "0.6.30"

lazy val root = (project in file(".")).settings(
  name := "scala3-aoc-2020",
  scalacOptions ++= Seq("-Wunused:imports", "-Werror", "-deprecation", "-Wvalue-discard"),
  libraryDependencies ++= Seq(
    "org.scala-lang.modules" %% "scala-parallel-collections" % "1.2.0",
    "org.scala-lang.modules" %% "scala-collection-contrib" % "0.4.0",
    "org.scalanlp" %% "breeze" % "2.1.0",
    "org.tritsch" %% "scala-corner" % "1.0.4",
    "dev.zio" %% "zio" % "2.1.13",
    "dev.zio" %% "zio-test" % "2.1.13" % Test,
    "dev.zio" %% "zio-test-sbt" % "2.1.13" % Test,
  ),
  testFrameworks += new TestFramework("zio.test.sbt.ZTestFramework"),
  Test / fork := true,
  Test / javaOptions ++= Seq("-Xss1G", "-Xmx10G"),
)
