ThisBuild / scalaVersion := "3.3.4"

lazy val root = (project in file("."))
  .settings(
    name := "agripanen",
    version := "0.1.0",
    libraryDependencies ++= Seq(
      "com.lihaoyi"   %% "cask"    % "0.9.4",
      "com.lihaoyi"   %% "upickle" % "3.3.1",
      "org.scalameta" %% "munit"   % "1.0.2" % Test
    ),
    Compile / mainClass := Some("agripanen.Main"),
    Compile / run / fork := true
  )
