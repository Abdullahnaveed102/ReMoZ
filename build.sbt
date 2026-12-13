// ReMoZ | IDE and SBT entry point. The locked CLI is the artifact reference build.
ThisBuild / scalaVersion := "2.13.10"
ThisBuild / version := "0.1.0-local"

lazy val parts = Seq("library", "library/common", "compressors", "examples")
lazy val root = (project in file(".")).settings(
  name := "remoz",
  Compile / unmanagedSourceDirectories := parts.map(baseDirectory.value / _ / "src/main/scala") :+
    (baseDirectory.value / "library/common/hardfloat"),
  Test / unmanagedSourceDirectories := parts.map(baseDirectory.value / _ / "src/test/scala"),
  Compile / unmanagedResourceDirectories := Seq(baseDirectory.value / "library/src/main/resources"),
  Test / unmanagedResourceDirectories := Seq(baseDirectory.value / "library/src/test/resources"),
  libraryDependencies ++= Seq(
    "edu.berkeley.cs" %% "chisel3" % "3.5.6",
    "edu.berkeley.cs" %% "chiseltest" % "0.5.6" % Test
  ),
  addCompilerPlugin("edu.berkeley.cs" % "chisel3-plugin" % "3.5.6" cross CrossVersion.full),
  scalacOptions ++= Seq("-language:reflectiveCalls"),
  Test / fork := true,
  Test / parallelExecution := false,
  Test / javaOptions ++= Seq("-Xss16m", "-XX:ActiveProcessorCount=4"),
  Test / envVars := Map("PATH" -> (baseDirectory.value / "tools/serialized_make").toString.concat(":" + sys.env("PATH")))
)
