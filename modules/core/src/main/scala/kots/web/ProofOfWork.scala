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

/** Leading zero bits a proof-of-work answer needs, 1 to 32. */
final class Difficulty private (val bits: Int) extends AnyVal

object Difficulty {
  def parse(bits: Int): Either[String, Difficulty] =
    if (bits >= 1 && bits <= 32) Right(new Difficulty(bits)) else Left(s"difficulty outside 1 to 32 bits: $bits")
}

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
    val payload = s"$id.${now.plusMillis(lifetime.toMillis).getEpochSecond}.${difficulty.bits}"
    s"$payload.${signature(scope, payload)}"
  }

  /** Checks an answer `challenge:nonce` of the scope at the given instant. */
  def verify(scope: String, answer: String, now: Instant): Either[ProofRefusal, Solved] =
    for {
      read <- ProofOfWork.parts(answer).toRight(ProofRefusal.Malformed)
      _ <- Either.cond(MessageDigest.isEqual(read.carried.getBytes(UTF_8), signature(scope, read.payload).getBytes(UTF_8)), (), ProofRefusal.Forged)
      _ <- Either.cond(read.expiresAt.isAfter(now), (), ProofRefusal.Expired)
      _ <- Either.cond(ProofOfWork.zeroBits(ProofOfWork.digest(read.challenge, read.nonce)) >= read.bits, (), ProofRefusal.Weak)
    } yield Solved(read.id, read.expiresAt)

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

  private val Nonce = "^[0-9a-z]{1,32}$".r

  def of(key: Array[Byte]): Either[String, ProofOfWork] =
    if (key.isEmpty) Left("proof-of-work key is empty") else Right(new ProofOfWork(key.clone()))

  /** Finds a nonce that answers the challenge; for clients and tests. */
  def solve(challenge: String): String = {
    val bits = challenge.split('.').lift(2).flatMap(raw => Try(raw.toInt).toOption).getOrElse(32)
    Iterator.from(0).map(Integer.toString(_, 36)).find(nonce => zeroBits(digest(challenge, nonce)) >= bits).get
  }

  private[web] def digest(challenge: String, nonce: String): Array[Byte] =
    MessageDigest.getInstance("SHA-256").digest(s"$challenge:$nonce".getBytes(UTF_8))

  private[web] def zeroBits(bytes: Array[Byte]): Int = {
    val firstSet = bytes.indexWhere(_ != 0)
    if (firstSet < 0) bytes.length * 8 else firstSet * 8 + Integer.numberOfLeadingZeros(bytes(firstSet) & 0xff) - 24
  }

  private final case class Parts(payload: String, id: UUID, expiresAt: Instant, bits: Int, carried: String, nonce: String) {
    def challenge: String = s"$payload.$carried"
  }

  private def parts(answer: String): Option[Parts] = {
    val at = answer.lastIndexOf(':')
    if (at < 0) None
    else {
      val (challenge, nonce) = (answer.take(at), answer.drop(at + 1))
      challenge.split('.') match {
        case Array(rawId, rawExpiry, rawBits, carried) if Nonce.pattern.matcher(nonce).matches() =>
          for {
            id <- Try(UUID.fromString(rawId)).toOption
            expiry <- Try(rawExpiry.toLong).toOption
            bits <- Try(rawBits.toInt).toOption.filter(b => b >= 1 && b <= 32)
          } yield Parts(s"$rawId.$rawExpiry.$rawBits", id, Instant.ofEpochSecond(expiry), bits, carried, nonce)
        case _ => None
      }
    }
  }
}
