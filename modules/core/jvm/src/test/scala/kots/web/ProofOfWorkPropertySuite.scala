package kots.web

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import munit.ScalaCheckSuite
import org.scalacheck.Gen
import org.scalacheck.Prop.forAll

import java.time.Instant
import java.util.UUID
import scala.concurrent.duration._

class ProofOfWorkPropertySuite extends ScalaCheckSuite {

  private final class Case(key: Array[Byte], val scope: String, val id: UUID, val now: Instant, life: FiniteDuration, val bits: Int) {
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

  property("a zero count matches the leading zero bits of the bytes") {
    forAll(Gen.listOfN(32, Gen.choose(Byte.MinValue, Byte.MaxValue))) { bytes =>
      val bits = bytes.flatMap(b => (7 to 0 by -1).map(i => (b >> i) & 1))
      ProofOfWork.zeroBits(bytes.toArray) == bits.takeWhile(_ == 0).size
    }
  }
}
