addCommandAlias("format", "scalafixAll; scalafmtAll; scalafmtSbt")
addCommandAlias("check", "scalafmtCheckAll; scalafmtSbtCheck; scalafixAll --check; test")

ThisBuild / scalaVersion      := "3.10.1"
ThisBuild / semanticdbEnabled := true
ThisBuild / scalacOptions += "-Wunused:imports"

lazy val slickVersion = "3.6.1"
lazy val mailVersion  = "10.1.0"

lazy val root = (project in file("."))
  .enablePlugins(PlayScala)
  .settings(
    name         := "lwm-reloaded",
    version      := "1.0",
    organization := "lwm",
    maintainer   := "alexander.dobrynin@th-koeln.de",
    libraryDependencies ++= Seq(guice, ws),
    libraryDependencies ++= lwmDependencies,
    Test / fork := true, // The test JVM owns the embedded PostgreSQL process.
    // The default below /tmp breaks as soon as a cleanup removes its marker file.
    Test / javaOptions += s"-Dot.epg.working-dir=${target.value / "embedded-pg"}",
    libraryDependencies ++= testDependencies,
    libraryDependencies ++= postgresDependencies,
    libraryDependencies ++= mailDependencies
  )

lazy val testDependencies = Seq(
  ("io.zonky.test" % "embedded-postgres" % "2.2.3" % Test)
    .excludeAll(ExclusionRule(organization = "io.zonky.test.postgres")),
  "io.zonky.test.postgres"  % s"embedded-postgres-binaries-$postgresPlatform" % "19.0.0"                           % Test,
  "org.scalatest"          %% "scalatest"                                     % "3.2.20"                           % Test,
  "org.scalatestplus.play" %% "scalatestplus-play"                            % "7.0.2"                            % Test,
  "org.scalatestplus"      %% "scalacheck-1-20"                               % "3.2.20.0"                         % Test,
  "org.scalatestplus"      %% "mockito-5-23"                                  % "3.2.20.0"                         % Test,
  "org.apache.pekko"       %% "pekko-testkit"                                 % play.core.PlayVersion.pekkoVersion % Test
)

lazy val postgresPlatform = {
  val os   = if (scala.util.Properties.isMac) "darwin" else if (scala.util.Properties.isWin) "windows" else "linux"
  val arch = sys.props("os.arch") match {
    case "aarch64" | "arm64" => "arm64v8"
    case "x86_64" | "amd64"  => "amd64"
    case other               => sys.error(s"Unsupported test PostgreSQL architecture: $other")
  }
  s"$os-$arch"
}

lazy val lwmDependencies = Seq(
  "org.playframework"    %% "play-json"     % "3.0.6",
  "commons-io"            % "commons-io"    % "2.22.0",
  "org.apache.poi"        % "poi"           % "6.0.0",
  "com.github.jwt-scala" %% "jwt-play-json" % "12.0.0"
)

lazy val postgresDependencies = Seq(
  "com.typesafe.slick"  %% "slick"                 % slickVersion,
  "com.typesafe.slick"  %% "slick-hikaricp"        % slickVersion,
  "com.github.tminglei" %% "slick-pg"              % "0.23.1",
  "org.playframework"   %% "play-slick"            % "6.2.0",
  "org.playframework"   %% "play-slick-evolutions" % "6.2.0",
  "org.postgresql"       % "postgresql"            % "42.7.15"
)

lazy val mailDependencies = Seq(
  "org.playframework" %% "play-mailer"       % mailVersion,
  "org.playframework" %% "play-mailer-guice" % mailVersion
)
