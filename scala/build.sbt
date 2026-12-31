ThisBuild / scalaVersion := "3.10.1"

lazy val root = (project in file("."))
  .settings(
    name := "advent-of-code",
    scalacOptions ++= Seq("-deprecation", "-feature", "-unchecked"),
    Compile / resourceDirectory := baseDirectory.value / "resources",
    libraryDependencies ++= Seq(
      "io.github.omar-s-ta" %% "elven" % "0.1.0",
      "org.scalameta" %% "munit" % "1.3.6" % Test
    )
  )
