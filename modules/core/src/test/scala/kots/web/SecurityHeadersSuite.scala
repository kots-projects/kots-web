package kots.web

import cats.effect.IO
import munit.CatsEffectSuite
import org.http4s.{Header, HttpApp, HttpRoutes, Method, Request, Response, Status, Uri}
import org.typelevel.ci.CIString

import scala.concurrent.duration._

final class SecurityHeadersSuite extends CatsEffectSuite {

  private def value(response: Response[IO], name: String): Option[String] =
    response.headers.get(CIString(name)).map(_.head.value)

  private def request(uri: String) = Request[IO](Method.GET, Uri.unsafeFromString(uri))

  private val dynamic: HttpApp[IO] = HttpApp[IO](_ => IO.pure(Response[IO](Status.Ok).withEntity("""{"a":1}""")))

  private def assertDefaults(response: Response[IO]): Unit = {
    assertEquals(
      value(response, "Content-Security-Policy"),
      Some("default-src 'none'; frame-ancestors 'none'; base-uri 'none'; form-action 'none'")
    )
    assertEquals(value(response, "X-Content-Type-Options"), Some("nosniff"))
    assertEquals(value(response, "X-Frame-Options"), Some("DENY"))
    assertEquals(value(response, "Referrer-Policy"), Some("no-referrer"))
    assertEquals(value(response, "Strict-Transport-Security"), Some("max-age=31536000; includeSubDomains"))
    assertEquals(value(response, "Cache-Control"), Some("no-store"))
  }

  test("a dynamic answer carries every default header") {
    SecurityHeaders.default.httpApp(dynamic).run(request("/x")).map(assertDefaults)
  }

  test("a static answer carries every default header") {
    for {
      routes <- StaticRoutes[IO](fs2.io.file.Path("."))
      response <- SecurityHeaders.default.routes(routes).orNotFound.run(request("/build.sbt"))
    } yield assertDefaults(response)
  }

  test("a refusal answered by the app carries them too") {
    SecurityHeaders.default
      .httpApp(HttpRoutes.empty[IO].orNotFound)
      .run(request("/x"))
      .map(response => assertDefaults(response))
  }

  test("a header set by the route for itself is kept for policy and cache") {
    val app = HttpApp[IO](_ =>
      IO.pure(
        Response[IO](Status.Ok).putHeaders(
          Header.Raw(CIString("Content-Security-Policy"), "default-src 'self'"),
          Header.Raw(CIString("Cache-Control"), "max-age=60")
        )
      )
    )
    SecurityHeaders.default.httpApp(app).run(request("/x")).map { response =>
      assertEquals(value(response, "Content-Security-Policy"), Some("default-src 'self'"))
      assertEquals(value(response, "Cache-Control"), Some("max-age=60"))
      assertEquals(value(response, "X-Content-Type-Options"), Some("nosniff"))
    }
  }

  test("a route cannot weaken the fixed headers") {
    val app = HttpApp[IO](_ =>
      IO.pure(Response[IO](Status.Ok).putHeaders(Header.Raw(CIString("X-Frame-Options"), "ALLOWALL")))
    )
    SecurityHeaders.default.httpApp(app).run(request("/x")).map { response =>
      assertEquals(value(response, "X-Frame-Options"), Some("DENY"))
    }
  }

  test("the configuration changes the policy values") {
    val configured = SecurityHeaders(
      contentSecurityPolicy = "default-src 'self'",
      frameOptions = FrameOptions.SameOrigin,
      referrerPolicy = ReferrerPolicy.SameOrigin,
      transportSecurity = Some(TransportSecurity(30.days, includeSubDomains = false)),
      cacheControl = "no-cache"
    )
    configured.httpApp(dynamic).run(request("/x")).map { response =>
      assertEquals(value(response, "Content-Security-Policy"), Some("default-src 'self'"))
      assertEquals(value(response, "X-Frame-Options"), Some("SAMEORIGIN"))
      assertEquals(value(response, "Referrer-Policy"), Some("same-origin"))
      assertEquals(value(response, "Strict-Transport-Security"), Some("max-age=2592000"))
      assertEquals(value(response, "Cache-Control"), Some("no-cache"))
    }
  }

  test("transport security can be left out for plain transport") {
    SecurityHeaders.default.copy(transportSecurity = None).httpApp(dynamic).run(request("/x")).map { response =>
      assertEquals(value(response, "Strict-Transport-Security"), None)
    }
  }
}
