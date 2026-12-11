addCommandAlias("format", "scalafixAll; scalafmtAll")

ThisBuild / scalaVersion      := "3.10.1"
ThisBuild / semanticdbEnabled := true
ThisBuild / scalacOptions += "-Wunused:imports"

lazy val slickVersion = "3.6.1"
lazy val mailVersion = "10.1.0"

lazy val root = (project in file("."))
  .enablePlugins(PlayScala)
  .settings(
    name := "lwm-reloaded",
    version := "1.0",
    organization := "lwm",
    maintainer := "alexander.dobrynin@th-koeln.de",
    libraryDependencies ++= Seq(guice, ws),
    libraryDependencies ++= lwmDependencies,
    libraryDependencies ++= testDependencies,
    libraryDependencies ++= postgresDependencies,
    libraryDependencies ++= mailDependencies
  )

lazy val testDependencies = Seq(
  "org.scalatest" %% "scalatest" % "3.2.20" % Test,
  "org.scalatestplus.play" %% "scalatestplus-play" % "7.0.2" % Test,
  "org.scalatestplus" %% "scalacheck-1-20" % "3.2.20.0" % Test,
  "org.scalatestplus" %% "mockito-5-23" % "3.2.20.0" % Test,
  "org.apache.pekko" %% "pekko-testkit" % play.core.PlayVersion.pekkoVersion % Test
)

lazy val lwmDependencies = Seq(
  "org.playframework" %% "play-json" % "3.0.6",
  "commons-io" % "commons-io" % "2.22.0",
  "org.apache.poi" % "poi" % "6.0.0",
  "com.github.jwt-scala" %% "jwt-play-json" % "12.0.0"
)

lazy val postgresDependencies = Seq(
  "com.typesafe.slick" %% "slick" % slickVersion,
  "com.typesafe.slick" %% "slick-hikaricp" % slickVersion,
  "org.postgresql" % "postgresql" % "42.7.15"
)

lazy val mailDependencies = Seq(
  "org.playframework" %% "play-mailer" % mailVersion,
  "org.playframework" %% "play-mailer-guice" % mailVersion
)
