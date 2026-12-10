lazy val slickVersion = "3.4.1"
lazy val mailVersion = "10.1.0"

lazy val root = (project in file("."))
  .enablePlugins(PlayScala)
  .settings(
    name := "lwm-reloaded",
    version := "1.0",
    organization := "lwm",
    scalaVersion := "2.13.18",
    maintainer := "alexander.dobrynin@th-koeln.de",
    libraryDependencies ++= Seq(guice, ws),
    libraryDependencies ++= lwmDependencies,
    libraryDependencies ++= testDependencies,
    libraryDependencies ++= postgresDependencies,
    libraryDependencies ++= keycloakDependencies,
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
  "commons-io" % "commons-io" % "2.6",
  "org.apache.poi" % "poi" % "4.1.2",
  "joda-time" % "joda-time" % "2.12.2"
)

lazy val postgresDependencies = Seq(
  "com.typesafe.slick" %% "slick" % slickVersion,
  "com.typesafe.slick" %% "slick-hikaricp" % slickVersion,
  "org.postgresql" % "postgresql" % "42.5.1"
)

lazy val keycloakDependencies = Seq(
  "org.keycloak" % "keycloak-core" % "4.7.0.Final",
  "org.keycloak" % "keycloak-adapter-core" % "4.7.0.Final",
  "org.jboss.logging" % "jboss-logging" % "3.3.0.Final",
  "org.apache.httpcomponents" % "httpclient" % "4.5.1"
)

lazy val mailDependencies = Seq(
  "org.playframework" %% "play-mailer" % mailVersion,
  "org.playframework" %% "play-mailer-guice" % mailVersion
)
