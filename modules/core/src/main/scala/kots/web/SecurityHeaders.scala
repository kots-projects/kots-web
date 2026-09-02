package kots.web

import cats.Monad
import org.http4s.{Header, Headers, HttpApp, HttpRoutes, Response}
import org.typelevel.ci.CIString

import scala.concurrent.duration._

/** Framing rule sent as X-Frame-Options. */
sealed abstract class FrameOptions(val value: String) extends Product with Serializable

object FrameOptions {
  case object Deny extends FrameOptions("DENY")
  case object SameOrigin extends FrameOptions("SAMEORIGIN")
}

/** Referrer rule sent as Referrer-Policy. */
sealed abstract class ReferrerPolicy(val value: String) extends Product with Serializable

object ReferrerPolicy {
  case object NoReferrer extends ReferrerPolicy("no-referrer")
  case object SameOrigin extends ReferrerPolicy("same-origin")
}

/** Strict-Transport-Security parameters. */
final case class TransportSecurity(maxAge: FiniteDuration, includeSubDomains: Boolean) {
  def value: String = s"max-age=${maxAge.toSeconds}" + (if (includeSubDomains) "; includeSubDomains" else "")
}

/** Security headers for every answer; policy and cache yield to the route. */
final case class SecurityHeaders(
    contentSecurityPolicy: String = SecurityHeaders.StrictPolicy,
    frameOptions: FrameOptions = FrameOptions.Deny,
    referrerPolicy: ReferrerPolicy = ReferrerPolicy.NoReferrer,
    transportSecurity: Option[TransportSecurity] = Some(TransportSecurity(365.days, includeSubDomains = true)),
    cacheControl: String = "no-store"
) {

  private def header(name: String, value: String): Header.Raw = Header.Raw(CIString(name), value)

  private val fixed: List[Header.Raw] =
    List(
      header("X-Content-Type-Options", "nosniff"),
      header("X-Frame-Options", frameOptions.value),
      header("Referrer-Policy", referrerPolicy.value)
    ) ++ transportSecurity.map(policy => header("Strict-Transport-Security", policy.value))

  private val defaults: List[Header.Raw] =
    List(header("Content-Security-Policy", contentSecurityPolicy), header("Cache-Control", cacheControl))

  def apply[F[_]](response: Response[F]): Response[F] = {
    val absent = defaults.filterNot(found => response.headers.get(found.name).isDefined)
    val withoutFixed = response.headers.headers.filterNot(found => fixed.exists(_.name == found.name))
    response.withHeaders(Headers(withoutFixed ++ fixed ++ absent))
  }

  def httpApp[F[_]: Monad](app: HttpApp[F]): HttpApp[F] = app.map(apply(_))

  def routes[F[_]: Monad](routes: HttpRoutes[F]): HttpRoutes[F] =
    HttpRoutes[F](request => routes(request).map(apply(_)))
}

object SecurityHeaders {

  val StrictPolicy: String = "default-src 'none'; frame-ancestors 'none'; base-uri 'none'; form-action 'none'"

  val default: SecurityHeaders = SecurityHeaders()
}
