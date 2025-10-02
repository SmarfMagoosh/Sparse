ThisBuild / version := "0.1.0-SNAPSHOT"

ThisBuild / scalaVersion := "3.3.2"

lazy val root = (project in file("."))
  .settings(
    name := "sparse",
    version := "0.1.0",
    scalaVersion := "3.3.2",
    assembly / mainClass := Some("com.sparse.Main")
  )

assembly / assemblyJarName := "sparse.jar"

libraryDependencies += "org.scala-lang.modules" %% "scala-parser-combinators" % "2.4.0"