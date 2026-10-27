import sbt._

object Dependencies {

  val catsEffect = "org.typelevel" %% "cats-effect" % "3.7.1"
  val catsEffectTestkit = "org.typelevel" %% "cats-effect-testkit" % "3.7.1" % Test
  val http4sDsl = "org.http4s" %% "http4s-dsl" % "0.23.30"
  val munit = "org.scalameta" %% "munit" % "1.3.6" % Test
  val munitCatsEffect = "org.typelevel" %% "munit-cats-effect" % "2.1.0" % Test
  val munitScalacheck = "org.scalameta" %% "munit-scalacheck" % "1.3.1" % Test

  val scala213 = "2.13.18"
  val scala3 = "3.3.8"
}
