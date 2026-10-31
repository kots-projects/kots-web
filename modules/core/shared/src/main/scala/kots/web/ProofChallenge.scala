package kots.web

import java.nio.charset.StandardCharsets.UTF_8
import java.util.UUID
import scala.util.Try

/** Leading zero bits a proof-of-work answer needs, 1 to 32. */
final class Difficulty private (val bits: Int) extends AnyVal

object Difficulty {
  def parse(bits: Int): Either[String, Difficulty] =
    if (bits >= 1 && bits <= 32) Right(new Difficulty(bits)) else Left(s"difficulty outside 1 to 32 bits: $bits")
}

/** A challenge read from its text: what it signs, and the signature. */
final class ProofChallenge private (
    val id: UUID,
    val expiry: Long,
    val difficulty: Difficulty,
    private[web] val payload: String,
    private[web] val carried: String,
) {

  def text: String = ProofChallenge.signed(payload, carried)

  /** The answer a nonce gives: the text that is hashed and sent back. */
  def answer(nonce: String): String = ProofChallenge.answer(text, nonce)

  private[web] def input(nonce: String): Array[Byte] = answer(nonce).getBytes(UTF_8)

  /** Whether the digest of an answer has the zero bits of the difficulty. */
  private[web] def meets(digest: Array[Byte]): Boolean = ProofChallenge.zeroBits(digest) >= difficulty.bits
}

object ProofChallenge {

  /** An answer `challenge:nonce` read from its text. */
  private[web] final case class Answered(challenge: ProofChallenge, nonce: String)

  /** The challenge of `id.expiry.bits.signature`; anything else is refused. */
  def parse(text: String): Either[String, ProofChallenge] =
    text.split('.') match {
      case Array(rawId, rawExpiry, rawBits, carried) =>
        for {
          id <- Try(UUID.fromString(rawId)).toOption.toRight("challenge id is not a uuid")
          expiry <- Try(rawExpiry.toLong).toOption.toRight("challenge expiry is not a number")
          bits <- Try(rawBits.toInt).toOption.toRight("challenge difficulty is not a number")
          difficulty <- Difficulty.parse(bits)
        } yield new ProofChallenge(id, expiry, difficulty, s"$rawId.$rawExpiry.$rawBits", carried)
      case _ => Left("challenge is not id.expiry.bits.signature")
    }

  /** The nonce at a place of the search order: the place in base 36. */
  private[web] def nonce(place: Long): String = java.lang.Long.toString(place, 36)

  /** Leading zero bits of the bytes. */
  private[web] def zeroBits(bytes: Array[Byte]): Int = {
    val firstSet = bytes.indexWhere(_ != 0)
    if (firstSet < 0) bytes.length * 8 else firstSet * 8 + Integer.numberOfLeadingZeros(bytes(firstSet) & 0xff) - 24
  }

  private[web] def read(answer: String): Option[Answered] = {
    val at = answer.lastIndexOf(':')
    if (at < 0) None
    else Some(answer.drop(at + 1)).filter(isNonce).flatMap(nonce => parse(answer.take(at)).toOption.map(Answered(_, nonce)))
  }

  /** What a challenge signs: its id, its expiry in epoch seconds, its bits. */
  private[web] def payload(id: UUID, expiry: Long, difficulty: Difficulty): String = s"$id.$expiry.${difficulty.bits}"

  private[web] def signed(payload: String, signature: String): String = s"$payload.$signature"

  private[web] def answer(challenge: String, nonce: String): String = s"$challenge:$nonce"

  private def isNonce(nonce: String): Boolean =
    nonce.nonEmpty && nonce.length <= 32 && nonce.forall(c => (c >= '0' && c <= '9') || (c >= 'a' && c <= 'z'))
}
