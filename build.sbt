name := "lattopt"

version := "0.2"

// `sbt +testFull` runs the tests with all versions; without `+`, sbt uses
// `scalaVersion`
crossScalaVersions := Seq("2.11.12", "2.12.21", "2.13.18")

scalaVersion := crossScalaVersions.value.head

scalacOptions ++= Seq("-deprecation", "-feature", "-unchecked")

javacOptions ++= Seq("-source", "17", "-target", "17")

// 1.15.2 is the last version of ScalaCheck that is available for Scala 2.11
libraryDependencies += "org.scalacheck" %% "scalacheck" % "1.15.2" % Test
