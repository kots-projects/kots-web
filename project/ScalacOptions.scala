import sbt.*

object ScalacOptions {

  def forVersion(version: String): Seq[String] =
    if (version.startsWith("3")) Seq("-deprecation", "-feature")
    else Seq("-deprecation", "-feature", "-Xlint", "-Werror", "-Wunused:imports")
}
