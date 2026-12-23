enablePlugins(JavaAppPackaging)

lazy val http4sVersion = "0.23.39"

organization := "io.github.jjst"
scalaVersion := "2.13.18"
name := "ultimate-tictactoe-server"
version := sys.env.getOrElse("VERSION", "0.0.0-SNAPSHOT")

libraryDependencies ++= Seq(
  "org.http4s" %% "http4s-ember-server" % http4sVersion,
  "org.http4s" %% "http4s-dsl" % http4sVersion,
  "com.typesafe.scala-logging" %% "scala-logging" % "3.9.5",
  "ch.qos.logback" % "logback-classic" % "1.5.38",
  "org.scalatest" %% "scalatest" % "3.2.19" % Test
)

scalacOptions ++= Seq(
  "-deprecation",
  "-feature",
  "-unchecked",
  "-Xlint",
  "-Wunused:imports,privates,locals,patvars",
  "-Werror"
)
addCommandAlias("check", ";scalafmtSbtCheck;scalafmtCheckAll;test")
addCommandAlias("fmt", ";scalafmtSbt;scalafmtAll")
