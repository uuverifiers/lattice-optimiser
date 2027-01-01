
lazy val commonSettings = Seq(
    name                 := "lattopt",
    organization         := "uuverifiers",
    version              := "0.2",
    homepage             := Some(url("https://github.com/uuverifiers/lattice-optimiser")),
    licenses             := Seq("BSD-3-Clause" -> url("https://opensource.org/licenses/BSD-3-Clause")),
    scmInfo              := Some(ScmInfo(
                                   url("https://github.com/uuverifiers/lattice-optimiser"),
                                   "scm:git@github.com/uuverifiers/lattice-optimiser.git")),
    developers           := List(
                              Developer(
                                id    = "pruemmer",
                                name  = "Philipp Ruemmer",
                                email = "ph_r@gmx.net",
                                url   = url("https://philipp.ruemmer.org")
                              ),
                              Developer(
                                id    = "hhojjat",
                                name  = "Hossein Hojjat",
                                email = "hhojjat@gmail.com",
                                url   = url("https://cs.rit.edu/~hh/")
                              )
                            ),
    description          := "lattopt is a Scala library for solving optimization problems on lattices.",
    crossScalaVersions   := Seq("2.11.12", "2.12.21", "2.13.18")
    scalaVersion         := crossScalaVersions.value.head
    run / fork           := true,
    Global / cancelable  := true,
    publishTo := Some(Resolver.file("file", new File( "/tmp/shared-repo" )) )
)

lazy val root = (project in file(".")).
    settings(commonSettings: _*).
//
    settings(
      scalacOptions ++= Seq("-deprecation", "-feature", "-unchecked"),
      javacOptions ++= Seq("-source", "11", "-target", "11"),
//
      // 1.15.2 is the last version of ScalaCheck that is available for Scala 2.11
      libraryDependencies += "org.scalacheck" %% "scalacheck" % "1.15.2" % Test
    )

