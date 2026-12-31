import java.time.{Year, ZoneOffset}
import sbt.complete.DefaultParsers.*

ThisBuild / scalaVersion := "3.10.1"

lazy val newDay = inputKey[Unit](
  "Scaffold DayNN.scala, DayNNSuite.scala, and input files: newDay <day> [year]"
)

lazy val root = (project in file("."))
  .settings(
    name := "advent-of-code",
    scalacOptions ++= Seq("-deprecation", "-feature", "-unchecked"),
    Compile / resourceDirectory := baseDirectory.value / "resources",
    libraryDependencies ++= Seq(
      "io.github.omar-s-ta" %% "elven" % "0.1.0",
      "org.scalameta" %% "munit" % "1.3.6" % Test
    ),
    newDay := Def.uncached {
      val currentYear = Year.now(ZoneOffset.UTC).getValue
      val (day, year) =
        ((Space ~> IntBasic) ~ (Space ~> IntBasic).?).parsed match {
          case (a, Some(b)) if a >= 2000 => (b, a)
          case (a, Some(b))              => (a, b)
          case (a, None)                 => (a, currentYear)
        }

      if (day < 1 || day > 25) {
        sys.error(s"day must be 1..25, got $day (usage: newDay <day> [year])")
      }

      val nn = f"$day%02d"
      val base = baseDirectory.value
      val resDir = (Compile / resourceDirectory).value / s"year$year"

      val files = Seq(
        base / "src" / "main" / "scala" / s"year$year" / s"Day$nn.scala" ->
          s"""package year$year
             |
             |import elven.all.*
             |
             |object Day$nn extends Day:
             |  type OutputOne = Any
             |  type OutputTwo = Any
             |
             |  def solveOne(input: Input): OutputOne =
             |    ???
             |
             |  def solveTwo(input: Input): OutputTwo =
             |    ???
             |
             |  @main def runDay$nn: Unit = run("year$year/day$nn.txt")
             |""".stripMargin,
        base / "src" / "test" / "scala" / s"year$year" / s"Day${nn}Suite.scala" ->
          s"""package year$year
             |
             |import elven.all.*
             |
             |class Day${nn}Suite extends munit.FunSuite:
             |  import Day$nn.*
             |
             |  val input = Input.Real("year$year/day$nn.txt")
             |  val sample1 = Input.Sample("year$year/sample${nn}-1.txt")
             |  val sample2 = Input.Sample("year$year/sample${nn}-2.txt")
             |
             |  test("part one"):
             |    assertEquals(solveOne(sample1), 0L)
             |
             |  test("part two"):
             |    assertEquals(solveTwo(sample2), 0L)
             |""".stripMargin,
        resDir / s"day$nn.txt" -> "",
        resDir / s"sample${nn}-1.txt" -> "",
        resDir / s"sample${nn}-2.txt" -> ""
      )

      files.foreach { case (path, body) =>
        if (path.exists()) println(s"skip (exists): $path")
        else {
          IO.write(path, body)
          println(s"create: $path")
        }
      }
    }
  )
