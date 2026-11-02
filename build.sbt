import Dependencies.*

lazy val commonSettings = Seq(
  organization := "io.github.kots-projects.web",
  licenses := List("LGPL-3.0-or-later" -> url("https://www.gnu.org/licenses/lgpl-3.0.html")),
  publishTo := Some(Registry.publishing("kots-web")),
  credentials ++= Registry.credentials,
  version := "0.2.1-SNAPSHOT",
  scalaVersion := scala213,
  crossScalaVersions := Seq(scala213, scala3),
  Compile / compile / scalacOptions ++= ScalacOptions.forVersion(scalaVersion.value),
  Test / publishArtifact := false,
  coverageEnabled := true,
  coverageMinimumStmtTotal := 85,
  coverageFailOnMinimum := true,
)

lazy val root = (project in file("."))
  .settings(commonSettings)
  .settings(name := "kots-web", publish / skip := true)
  .aggregate(core.jvm, core.js)

lazy val core = crossProject(JSPlatform, JVMPlatform).crossType(CrossType.Full).in(file("modules/core"))
  .settings(commonSettings)
  .settings(name := "kots-web-core", libraryDependencies ++= crossCommon.value)
  .jvmSettings(libraryDependencies ++= Seq(catsEffect, http4sDsl, munitCatsEffect, catsEffectTestkit))
  .jsSettings(coverageEnabled := scalaVersion.value.startsWith("2."))
