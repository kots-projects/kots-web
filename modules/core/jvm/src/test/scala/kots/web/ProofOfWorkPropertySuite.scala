package kots.web

import cats.effect.IO
import cats.syntax.all._
import cats.effect.unsafe.implicits.global
import munit.ScalaCheckSuite
import org.scalacheck.Gen
import org.scalacheck.Prop.forAll

import java.time.Instant
import java.util.UUID
import scala.concurrent.duration._

class ProofOfWorkPropertySuite extends ScalaCheckSuite {

  private final class Case(val key: Array[Byte], val scope: String, val id: UUID, val now: Instant, life: FiniteDuration, val bits: Int) {
    val proofs: ProofOfWork = ProofOfWork.of(key).toOption.get
    val challenge: String = proofs.challenge(scope, id, now, life, Difficulty.parse(bits).toOption.get)
    val expiresAt: Instant = Instant.ofEpochSecond(now.plusMillis(life.toMillis).getEpochSecond)
    def answer(nonce: String): String = s"$challenge:$nonce"
  }

  private val cases: Gen[Case] = for {
    key <- Gen.nonEmptyListOf(Gen.choose(Byte.MinValue, Byte.MaxValue)).map(_.toArray)
    scope <- Gen.alphaNumStr
    id <- Gen.uuid
    now <- Gen.choose(0L, 4102444800L).map(Instant.ofEpochSecond)
    life <- Gen.choose(1L, 86400L).map(_.seconds)
    bits <- Gen.choose(1, 10)
  } yield new Case(key, scope, id, now, life, bits)

  property("a solved answer is accepted before expiry and refused from expiry on") {
    forAll(cases) { c =>
      val answer = c.answer(ProofOfWork.solve(c.challenge))
      c.proofs.verify(c.scope, answer, c.expiresAt.minusSeconds(1)) == Right(Solved(c.id, c.expiresAt)) &&
      c.proofs.verify(c.scope, answer, c.expiresAt) == Left(ProofRefusal.Expired)
    }
  }

  property("a nonce below the difficulty is refused as weak") {
    forAll(cases) { c =>
      val weak = Iterator.from(0).map(Integer.toString(_, 36)).find(n => ProofOfWork.zeroBits(ProofOfWork.digest(c.challenge, n)) < c.bits).get
      c.proofs.verify(c.scope, c.answer(weak), c.now) == Left(ProofRefusal.Weak)
    }
  }

  property("a solved answer is spent once") {
    forAll(cases) { c =>
      val answer = c.answer(ProofOfWork.solve(c.challenge))
      val run = for {
        spent <- SpentProofs.inMemory[IO]
        first <- c.proofs.check(spent, c.scope, answer, c.now)
        second <- c.proofs.check(spent, c.scope, answer, c.now)
      } yield first.isRight && second == Left(ProofRefusal.Spent)
      run.unsafeRunSync()
    }
  }

  property("ranges searched in turn find the nonce the whole search finds") {
    forAll(cases, Gen.choose(1, 64)) { (c, stride) =>
      val challenge = ProofChallenge.parse(c.challenge).toOption.get
      Iterator.iterate(0L)(_ + stride).flatMap(ProofOfWork.search(challenge, _, stride)).next() == ProofOfWork.solve(c.challenge)
    }
  }

  private def signed(c: Case, payload: String): String = {
    val mac = javax.crypto.Mac.getInstance("HmacSHA256")
    mac.init(new javax.crypto.spec.SecretKeySpec(c.key, "HmacSHA256"))
    java.util.Base64.getUrlEncoder.withoutPadding.encodeToString(mac.doFinal(s"${c.scope}.$payload".getBytes(java.nio.charset.StandardCharsets.UTF_8)))
  }

  private val outOfRange: Gen[String] =
    Gen.oneOf(Gen.const(Long.MaxValue), Gen.const(Long.MinValue), Gen.choose(31556889864403200L, Long.MaxValue), Gen.choose(Long.MinValue, -31557014167219201L)).map(_.toString)

  private val unreadable: Gen[String] = Gen.oneOf(Gen.const(""), Gen.const("9" * 30), Gen.const("1e9"), Gen.alphaStr.map(_ + "x"))

  property("any text is refused with a reason, never raised") {
    forAll(cases, Gen.oneOf(org.scalacheck.Arbitrary.arbitrary[String], Gen.asciiPrintableStr)) { (c, text) =>
      scala.util.Try(c.proofs.verify(c.scope, text, c.now)).toOption.flatMap(_.left.toOption).exists(_.code.nonEmpty)
    }
  }

  property("an expiry out of range is refused, signed or not, never raised") {
    forAll(cases, outOfRange) { (c, expiry) =>
      val payload = s"${c.id}.$expiry.${c.bits}"
      scala.util.Try(c.proofs.verify(c.scope, s"$payload.${signed(c, payload)}:0", c.now)).toOption == Some(Left(ProofRefusal.Malformed)) &&
      scala.util.Try(c.proofs.verify(c.scope, s"$payload.${signed(c, "other")}:0", c.now)).toOption == Some(Left(ProofRefusal.Forged))
    }
  }

  property("an expiry that is no number is refused as malformed, signed or not") {
    forAll(cases, unreadable) { (c, expiry) =>
      val payload = s"${c.id}.$expiry.${c.bits}"
      List(signed(c, payload), signed(c, "other")).map(signature => scala.util.Try(c.proofs.verify(c.scope, s"$payload.$signature:0", c.now)).toOption) ==
        List(Some(Left(ProofRefusal.Malformed)), Some(Left(ProofRefusal.Malformed)))
    }
  }

  property("a signed expiry before now is refused as expired, and a check of it spends nothing") {
    forAll(cases, Gen.choose(-31557014167219200L, 0L)) { (c, expiry) =>
      val payload = s"${c.id}.$expiry.${c.bits}"
      val answer = s"$payload.${signed(c, payload)}:0"
      SpentProofs.inMemory[IO].flatMap(spent => c.proofs.check(spent, c.scope, answer, c.now).product(spent.size)).attempt.unsafeRunSync() ==
        Right((Left(ProofRefusal.Expired), 0))
    }
  }

  property("a zero count matches the leading zero bits of the bytes") {
    forAll(Gen.listOfN(32, Gen.choose(Byte.MinValue, Byte.MaxValue))) { bytes =>
      val bits = bytes.flatMap(b => (7 to 0 by -1).map(i => (b >> i) & 1))
      ProofOfWork.zeroBits(bytes.toArray) == bits.takeWhile(_ == 0).size
    }
  }
}
