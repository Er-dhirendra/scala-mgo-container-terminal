ThisBuild / version := "0.1.0-SNAPSHOT"

ThisBuild / scalaVersion := "2.12.20"

lazy val root = (project in file("."))
  .settings(
    name := "scala-mgo-container-terminal",
    libraryDependencies += "fr.iscpif" %% "mgo" % "3.32"
  )
