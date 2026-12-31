import java.time.{Year, ZoneOffset}
import sbt.complete.DefaultParsers.*

ThisBuild / scalaVersion := "3.10.1"

lazy val newDay = inputKey[Unit](
  "Scaffold DayNN.scala, DayNNSuite.scala, and input files: newDay <day> [year]"
)

def resolveDayYear(a: Int, bOpt: Option[Int]): (Int, Int) = {
  val currentYear = Year.now(ZoneOffset.UTC).getValue
  val (day, year) = bOpt match {
    case Some(b) if a >= 2000 => (b, a)
    case Some(b) => (a, b)
    case None => (a, currentYear)
  }
  if (day < 1 || day > 25) {
    sys.error(s"day must be 1..25, got $day (usage: <task> <day> [year])")
  }
  (day, year)
}

lazy val root = (project in file("."))
  .enablePlugins(ScalaNativePlugin)
  .settings(
    name := "advent-of-code",
    scalacOptions ++= Seq("-deprecation", "-feature", "-unchecked"),
    Compile / resourceDirectory := (baseDirectory.value / "resources").getCanonicalFile,
    nativeConfig ~= (_.withEmbedResources(true)),
    libraryDependencies ++= Seq(
      "io.github.omar-s-ta" %% "elven" % "0.2.0",
      "org.scalameta" %% "munit" % "1.3.6" % Test
    ),
    commands += Command.args("runDay", "<day> [year]") { (state, args) =>
      val (day, year) = args.flatMap(_.toIntOption) match {
        case Seq(a) if args.size == 1 => resolveDayYear(a, None)
        case Seq(a, b) if args.size == 2 => resolveDayYear(a, Some(b))
        case _ => sys.error("usage: runDay <day> [year]")
      }
      val main = f"year$year.runDay$day%02d"
      s"""set Compile / mainClass := Some("$main")""" :: "Compile / run" :: state
    },
    newDay := Def.uncached {
      val (a, bOpt) = ((Space ~> IntBasic) ~ (Space ~> IntBasic).?).parsed
      val (day, year) = resolveDayYear(a, bOpt)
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
