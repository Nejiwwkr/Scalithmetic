ThisBuild / version := "0.1.0-SNAPSHOT"

ThisBuild / scalaVersion := "3.3.7"

lazy val root = (project in file("."))
  .settings(
    name := "art of scala",
    libraryDependencies ++= Seq(
      "org.typelevel" %% "cats-core" % "2.13.0",
      "org.junit.jupiter" % "junit-jupiter" % "6.0.3" % Test
    ),
    Test / testOptions += Tests.Argument(TestFrameworks.JUnit, "-a", "-v")
  )
