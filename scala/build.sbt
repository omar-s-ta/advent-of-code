ThisBuild / scalaVersion := "3.10.1"

lazy val root = (project in file("."))
  .settings(
    name := "advent-of-code",
    Compile / resourceDirectory := baseDirectory.value / "resources",
    libraryDependencies += "org.scalameta" %% "munit" % "1.3.6" % Test
  )
