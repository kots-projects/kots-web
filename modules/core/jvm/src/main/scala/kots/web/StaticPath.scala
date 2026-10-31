package kots.web

/** A relative path proven free of traversal, separators, NUL and hidden names. */
final class StaticPath private (val segments: List[String]) {
  override def toString: String = segments.mkString("/")
}

object StaticPath {

  def parse(segments: List[String]): Either[PathRefusal, StaticPath] =
    if (segments.isEmpty) Left(PathRefusal.Empty)
    else
      segments.foldLeft[Either[PathRefusal, Unit]](Right(()))((acc, segment) => acc.flatMap(_ => check(segment)))
        .map(_ => new StaticPath(segments))

  private def check(segment: String): Either[PathRefusal, Unit] =
    if (segment.isEmpty) Left(PathRefusal.Empty)
    else if (segment.contains('\u0000')) Left(PathRefusal.Nul)
    else if (segment.contains('/') || segment.contains('\\')) Left(PathRefusal.Separator)
    else if (segment.contains('%')) Left(PathRefusal.Encoded)
    else if (segment == "." || segment == "..") Left(PathRefusal.Traversal)
    else if (segment.startsWith(".")) Left(PathRefusal.Hidden)
    else Right(())
}
