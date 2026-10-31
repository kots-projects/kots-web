package kots.web

import scala.concurrent.ExecutionContext
import scala.concurrent.Future
import scala.scalajs.js
import scala.scalajs.js.typedarray._
import scala.util.control.NoStackTrace

/** The platform offers no SHA-256 digest: no crypto, or no secure origin. */
case object DigestUnavailable extends RuntimeException("this platform offers no SHA-256 digest") with NoStackTrace

/** The nonce search over the platform's asynchronous digest, step by step. */
object ProofSolver {

  private[web] type Digest = Array[Byte] => Future[Array[Byte]]

  private val Step = 64

  /** The nonce that answers the challenge; fails with `DigestUnavailable`. */
  def solve(challenge: ProofChallenge)(implicit context: ExecutionContext): Future[String] =
    solve(challenge, platform)

  private[web] def solve(challenge: ProofChallenge, digest: Option[Digest])(implicit context: ExecutionContext): Future[String] =
    digest.fold(Future.failed[String](DigestUnavailable))(from(challenge, _, 0L))

  /** The first nonce of `count` places from `from` that answers, if any. */
  private[web] def search(challenge: ProofChallenge, digest: Digest, from: Long, count: Int)(implicit context: ExecutionContext): Future[Option[String]] =
    Future
      .traverse(List.range(0, count).map(offset => ProofChallenge.nonce(from + offset)))(nonce => digest(challenge.input(nonce)).map(bytes => nonce -> challenge.meets(bytes)))
      .map(_.collectFirst { case (nonce, true) => nonce })

  /** The digest of the platform's own crypto, none where it has none. */
  private[web] def platform(implicit context: ExecutionContext): Option[Digest] = {
    val crypto = js.Dynamic.global.globalThis.crypto
    if (present(crypto) && present(crypto.subtle)) Some(subtle(crypto.subtle)) else None
  }

  private def from(challenge: ProofChallenge, digest: Digest, place: Long)(implicit context: ExecutionContext): Future[String] =
    search(challenge, digest, place, Step).flatMap(_.fold(from(challenge, digest, place + Step))(Future.successful))

  private def subtle(crypto: js.Dynamic)(implicit context: ExecutionContext): Digest =
    bytes => crypto.digest("SHA-256", bytes.toTypedArray).asInstanceOf[js.Promise[ArrayBuffer]].toFuture.map(new Int8Array(_).toArray)

  private def present(value: js.Dynamic): Boolean = !js.isUndefined(value) && value != null
}
