package kots.web

import cats.Monad
import cats.effect.kernel.Ref
import cats.syntax.all._

import java.nio.charset.StandardCharsets.UTF_8
import java.security.MessageDigest
import java.time.Instant
import java.util.{Base64, UUID}
import javax.crypto.Mac
import javax.crypto.spec.SecretKeySpec
import scala.concurrent.duration.FiniteDuration
import scala.util.Try

/** Why a proof-of-work answer was refused. */
sealed abstract class ProofRefusal(val code: String) extends Product with Serializable

object ProofRefusal {
  case object Malformed extends ProofRefusal("proof_malformed")
  case object Forged extends ProofRefusal("proof_forged")
  case object Expired extends ProofRefusal("proof_expired")
  case object Weak extends ProofRefusal("proof_weak")
  case object Spent extends ProofRefusal("proof_spent")
}

/** A challenge answered in time: the id it is spent under and its expiry. */
final case class Solved(id: UUID, expiresAt: Instant)

/** The challenges spent so far, so that each answer is taken once. */
trait SpentProofs[F[_]] {

  /** Records the challenge; false when the scope already spent it. */
  def spend(scope: String, solved: Solved, now: Instant): F[Boolean]
}

/** Spent challenges in memory, dropped once they expire. */
final class MemSpentProofs[F[_]: Monad] private[web] (held: Ref[F, Map[(String, UUID), Instant]]) extends SpentProofs[F] {

  def spend(scope: String, solved: Solved, now: Instant): F[Boolean] =
    held.modify { spent =>
      val live = spent.filter { case (_, expiresAt) => expiresAt.isAfter(now) }
      val key = (scope, solved.id)
      if (live.contains(key)) (live, false) else (live.updated(key, solved.expiresAt), true)
    }

  def size: F[Int] = held.get.map(_.size)
}

object SpentProofs {
  def inMemory[F[_]: Monad: Ref.Make]: F[MemSpentProofs[F]] =
    Ref.of[F, Map[(String, UUID), Instant]](Map.empty).map(new MemSpentProofs(_))
}

/** Challenges signed per scope, answered by a nonce of enough zero bits. */
final class ProofOfWork private (key: Array[Byte]) {

  /** A challenge for the scope, open for the lifetime from now. */
  def challenge(scope: String, id: UUID, now: Instant, lifetime: FiniteDuration, difficulty: Difficulty): String = {
    val payload = ProofChallenge.payload(id, now.plusMillis(lifetime.toMillis).getEpochSecond, difficulty)
    ProofChallenge.signed(payload, signature(scope, payload))
  }

  /** Checks an answer `challenge:nonce` of the scope at the given instant. */
  def verify(scope: String, answer: String, now: Instant): Either[ProofRefusal, Solved] =
    for {
      read <- ProofChallenge.read(answer).toRight(ProofRefusal.Malformed)
      signed = signature(scope, read.challenge.payload)
      _ <- Either.cond(MessageDigest.isEqual(read.challenge.carried.getBytes(UTF_8), signed.getBytes(UTF_8)), (), ProofRefusal.Forged)
      expiresAt <- Try(Instant.ofEpochSecond(read.challenge.expiry)).toEither.leftMap(_ => ProofRefusal.Malformed)
      _ <- Either.cond(expiresAt.isAfter(now), (), ProofRefusal.Expired)
      _ <- Either.cond(read.challenge.meets(ProofOfWork.sha256(read.challenge.input(read.nonce))), (), ProofRefusal.Weak)
    } yield Solved(read.challenge.id, expiresAt)

  /** Verifies the answer, then spends it; a second use is refused. */
  def check[F[_]: Monad](spent: SpentProofs[F], scope: String, answer: String, now: Instant): F[Either[ProofRefusal, Solved]] =
    verify(scope, answer, now).flatTraverse(solved => spent.spend(scope, solved, now).map(Either.cond(_, solved, ProofRefusal.Spent)))

  private def signature(scope: String, payload: String): String = {
    val mac = Mac.getInstance(ProofOfWork.Hmac)
    mac.init(new SecretKeySpec(key, ProofOfWork.Hmac))
    Base64.getUrlEncoder.withoutPadding.encodeToString(mac.doFinal(s"$scope.$payload".getBytes(UTF_8)))
  }
}

object ProofOfWork {

  private val Hmac = "HmacSHA256"

  def of(key: Array[Byte]): Either[String, ProofOfWork] =
    if (key.isEmpty) Left("proof-of-work key is empty") else Right(new ProofOfWork(key.clone()))

  private val Stride = 4096

  /** The first nonce of `count` places from `from` that answers, if any. */
  def search(challenge: ProofChallenge, from: Long, count: Int): Option[String] =
    Iterator.range(0, count).map(offset => ProofChallenge.nonce(from + offset)).find(nonce => challenge.meets(sha256(challenge.input(nonce))))

  /** Finds a nonce that answers the challenge; a malformed one is an error. */
  def solve(challenge: String): String =
    ProofChallenge.parse(challenge).fold(reason => throw new IllegalArgumentException(reason), found)

  private def found(challenge: ProofChallenge): String =
    Iterator.iterate(0L)(_ + Stride).flatMap(search(challenge, _, Stride)).next()

  private[web] def digest(challenge: String, nonce: String): Array[Byte] = sha256(ProofChallenge.answer(challenge, nonce).getBytes(UTF_8))

  private[web] def zeroBits(bytes: Array[Byte]): Int = ProofChallenge.zeroBits(bytes)

  private def sha256(bytes: Array[Byte]): Array[Byte] = MessageDigest.getInstance("SHA-256").digest(bytes)
}
