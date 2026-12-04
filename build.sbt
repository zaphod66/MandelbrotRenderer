ThisBuild / scalaVersion := "3.3.9"
ThisBuild / organization := "dev.nscheller"
ThisBuild / version := "0.1.0-SNAPSHOT"

lazy val root = project.in(file(".")).settings(
  name := "mandelbrot-explorer",
  libraryDependencies ++= Seq(
    "org.typelevel" %% "cats-effect" % "3.7.1",
    "org.scalameta" %% "munit" % "1.0.4" % Test
  ),
  Compile / run / fork := true,
  Compile / mainClass := Some("mandelbrot.Main"),
  scalacOptions ++= Seq("-deprecation", "-feature", "-unchecked")
)
