package kots.web

import cats.effect.IO
import fs2.io.file.{Files, Path}
import munit.CatsEffectSuite
import org.http4s.{HttpRoutes, MediaType, Method, Request, Status, Uri}
import org.http4s.headers.`Content-Type`

final class StaticRoutesSuite extends CatsEffectSuite {

  private val hostileUris: List[String] = List(
    "/../outside.txt",
    "/a/../../outside.txt",
    "/%2e%2e/outside.txt",
    "/%2E%2E/outside.txt",
    "/..%2foutside.txt",
    "/%2e%2e%2foutside.txt",
    "/..%5coutside.txt",
    "/a%5cb.txt",
    "/page.txt%00.png",
    "/%00",
    "/.secret",
    "/.git/config",
    "/%2esecret",
    "/%252e%252e/outside.txt",
    "/",
    "/missing.txt",
    "/sub",
    "/link.txt",
    "/linkdir/outside.txt",
  )

  private val fixture = ResourceFunFixture(
    for {
      base <- Files[IO].tempDirectory
      root = base / "root"
      _ <- cats.effect.Resource.eval(
        Files[IO].createDirectories(root / "sub") *>
          Files[IO].writeUtf8(root / "page.txt")(fs2.Stream.emit("plain")).compile.drain *>
          Files[IO].writeUtf8(root / "site.css")(fs2.Stream.emit("a{}")).compile.drain *>
          Files[IO].writeUtf8(root / "sub" / "deep.js")(fs2.Stream.emit("x")).compile.drain *>
          Files[IO].writeUtf8(root / "blob.zzz")(fs2.Stream.emit("b")).compile.drain *>
          Files[IO].writeUtf8(root / ".secret")(fs2.Stream.emit("s")).compile.drain *>
          Files[IO].writeUtf8(base / "outside.txt")(fs2.Stream.emit("outside")).compile.drain *>
          Files[IO].createSymbolicLink(root / "link.txt", base / "outside.txt") *>
          Files[IO].createSymbolicLink(root / "linkdir", base)
      )
      routes <- cats.effect.Resource.eval(StaticRoutes[IO](root))
    } yield routes
  )

  private def get(routes: HttpRoutes[IO], uri: String) =
    routes.orNotFound.run(Request[IO](Method.GET, Uri.unsafeFromString(uri)))

  hostileUris.foreach { uri =>
    fixture.test(s"refuses $uri") { routes =>
      get(routes, uri).flatMap { response =>
        response.as[String].map { body =>
          assertEquals(response.status, Status.NotFound)
          assert(!body.contains("outside"))
        }
      }
    }
  }

  fixture.test("serves a plain file with its content type") { routes =>
    get(routes, "/page.txt").flatMap { response =>
      response.as[String].map { body =>
        assertEquals(response.status, Status.Ok)
        assertEquals(body, "plain")
        assertEquals(response.headers.get[`Content-Type`].map(_.mediaType), Some(MediaType.text.plain))
        assertEquals(response.contentLength, Some(5L))
      }
    }
  }

  fixture.test("serves a nested file") { routes =>
    get(routes, "/sub/deep.js").map(response => assertEquals(response.status, Status.Ok))
  }

  fixture.test("types a stylesheet") { routes =>
    get(routes, "/site.css").map(response =>
      assertEquals(response.headers.get[`Content-Type`].map(_.mediaType), Some(MediaType.text.css))
    )
  }

  fixture.test("falls back to a binary type for an unknown extension") { routes =>
    get(routes, "/blob.zzz").map(response =>
      assertEquals(response.headers.get[`Content-Type`].map(_.mediaType), Some(MediaType.application.`octet-stream`))
    )
  }

  fixture.test("leaves other methods unanswered") { routes =>
    routes.orNotFound
      .run(Request[IO](Method.POST, Uri.unsafeFromString("/page.txt")))
      .map(response => assertEquals(response.status, Status.NotFound))
  }
}
