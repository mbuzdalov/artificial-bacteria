lazy val main = project
  .in(file("."))
  .settings(name    := "artificial-bacteria",
            version := "0.0.0",
            scalaVersion := "3.10.1",
            organization := "net.mbuzdalov",
            scalacOptions ++= Seq("-deprecation", "-feature", "-unchecked"),
  )

libraryDependencies ++= Seq(
  "org.scalatest" %% "scalatest" % "3.2.20" % Test, // for unit testing
)
