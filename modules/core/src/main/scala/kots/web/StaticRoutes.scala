package kots.web

import cats.data.OptionT
import cats.effect.Async
import cats.syntax.all._
import fs2.io.file.{Files, Path}
import org.http4s.{HttpRoutes, MediaType, Method, Request, Response, Status}
import org.http4s.headers.{`Content-Length`, `Content-Type`}

/** Read-only file routes confined to a root directory. */
object StaticRoutes {

  def apply[F[_]: Async](root: Path): F[HttpRoutes[F]] =
    Files.forAsync[F].realPath(root).map(real => HttpRoutes[F](request => serve(real, request)))

  private def serve[F[_]: Async](root: Path, request: Request[F]): OptionT[F, Response[F]] =
    if (request.method != Method.GET) OptionT.none
    else
      StaticPath.parse(request.uri.path.segments.map(_.decoded()).toList) match {
        case Left(_) => OptionT.pure(notFound[F])
        case Right(path) =>
          OptionT.liftF(resolve(root, path).flatMap(_.fold(notFound[F].pure[F])(file(_))))
      }

  private def notFound[F[_]]: Response[F] = Response[F](Status.NotFound)

  private def resolve[F[_]: Async](root: Path, path: StaticPath): F[Option[Path]] = {
    val files = Files.forAsync[F]
    val target = path.segments.foldLeft(root)(_ / _)
    val confined = for {
      real <- files.realPath(target)
      regular <- files.isRegularFile(real)
    } yield Option.when(regular && real.startsWith(root))(real)
    confined.handleError(_ => None)
  }

  private def file[F[_]: Async](real: Path): F[Response[F]] = {
    val files = Files.forAsync[F]
    files.size(real).map { size =>
      val mediaType =
        MediaType.forExtension(real.extName.stripPrefix(".")).getOrElse(MediaType.application.`octet-stream`)
      Response[F](Status.Ok)
        .withBodyStream(files.readAll(real))
        .withContentType(`Content-Type`(mediaType))
        .putHeaders(`Content-Length`.unsafeFromLong(size))
    }
  }
}
