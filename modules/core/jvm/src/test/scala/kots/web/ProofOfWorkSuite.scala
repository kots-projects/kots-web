package kots.web

import cats.effect.IO
import cats.syntax.all._
import munit.CatsEffectSuite

import java.nio.charset.StandardCharsets.UTF_8
import java.time.Instant
import java.util.UUID
import scala.concurrent.duration._

class ProofOfWorkSuite extends CatsEffectSuite {

  private val now = Instant.parse("2026-12-11T10:00:00Z")
  private val id = UUID.fromString("3f2504e0-4f89-41d3-9a0c-0305e82c3301")
  private val proofs = ProofOfWork.of("instance key".getBytes(UTF_8)).toOption.get
  private val eight = Difficulty.parse(8).toOption.get

  private def answer(challenge: String): String = s"$challenge:${ProofOfWork.solve(challenge)}"

  private val fresh = proofs.challenge("tenant-a", id, now, 5.minutes, eight)

  test("a difficulty is 1 to 32 bits") {
    assertEquals(List(0, 1, 32, 33).map(Difficulty.parse(_).map(_.bits)).map(_.isRight), List(false, true, true, false))
  }

  test("a key must not be empty") {
    assert(ProofOfWork.of(Array.emptyByteArray).isLeft)
  }

  test("an answer that meets the difficulty within the lifetime is solved") {
    assertEquals(proofs.verify("tenant-a", answer(fresh), now.plusSeconds(299)), Right(Solved(id, now.plusSeconds(300))))
  }

  test("a solved answer hashes to at least the difficulty in leading zero bits") {
    val nonce = ProofOfWork.solve(fresh)
    assert(ProofOfWork.zeroBits(ProofOfWork.digest(fresh, nonce)) >= 8)
  }

  test("an answer at or past its lifetime is refused as expired") {
    assertEquals(proofs.verify("tenant-a", answer(fresh), now.plusSeconds(300)), Left(ProofRefusal.Expired))
  }

  test("an answer below the difficulty is refused as weak") {
    val weak = Iterator.from(0).map(Integer.toString(_, 36)).find(n => ProofOfWork.zeroBits(ProofOfWork.digest(fresh, n)) < 8).get
    assertEquals(proofs.verify("tenant-a", s"$fresh:$weak", now), Left(ProofRefusal.Weak))
  }

  test("a challenge of another scope or key, or with edited bits, is refused as forged") {
    val other = ProofOfWork.of("other key".getBytes(UTF_8)).toOption.get
    val easier = fresh.split('.') match { case Array(i, e, _, s) => s"$i.$e.1.$s"; case _ => fail("shape") }
    assertEquals(proofs.verify("tenant-b", answer(fresh), now), Left(ProofRefusal.Forged))
    assertEquals(other.verify("tenant-a", answer(fresh), now), Left(ProofRefusal.Forged))
    assertEquals(proofs.verify("tenant-a", answer(easier), now), Left(ProofRefusal.Forged))
  }

  test("an answer of the wrong shape is refused as malformed") {
    val shapes = List("", "no-colon", s"$fresh:", s"$fresh:NOT-BASE36", s"$fresh:${"a" * 33}", "a.b.c:1", s"x.1.8.sig:1", s"$id.x.8.sig:1", s"$id.1.99.sig:1")
    assertEquals(shapes.map(proofs.verify("tenant-a", _, now)), shapes.as(Left(ProofRefusal.Malformed)))
  }

  test("a solved answer is accepted once and refused as spent after") {
    for {
      spent <- SpentProofs.inMemory[IO]
      first <- proofs.check(spent, "tenant-a", answer(fresh), now)
      second <- proofs.check(spent, "tenant-a", answer(fresh), now)
    } yield assertEquals((first, second), (Right(Solved(id, now.plusSeconds(300))), Left(ProofRefusal.Spent)))
  }

  ProofVectors.All.foreach { known =>
    test(s"the known challenge of ${known.bits} bits is the one signed here, and its known nonce is found and solved") {
      val signed = proofs.challenge(ProofVectors.Scope, id, now, 5.minutes, Difficulty.parse(known.bits).toOption.get)
      SpentProofs.inMemory[IO].flatMap(proofs.check(_, ProofVectors.Scope, s"${known.challenge}:${known.nonce}", now)).map { checked =>
        assertEquals(signed, known.challenge)
        assertEquals(ProofOfWork.solve(known.challenge), known.nonce)
        assertEquals(checked, Right(Solved(id, now.plusSeconds(300))): Either[ProofRefusal, Solved])
      }
    }
  }

  test("a range before the known nonce finds none, and its place finds it") {
    val known = ProofVectors.All.last
    val challenge = ProofChallenge.parse(known.challenge).fold(fail(_), identity)
    assertEquals(ProofOfWork.search(challenge, 0L, known.place.toInt), None)
    assertEquals(ProofOfWork.search(challenge, known.place, 1), Some(known.nonce))
  }

  test("a malformed challenge is refused, never searched") {
    val shapes = List("", "a.b.c", s"$id.1.33.sig", s"$id.1.x.sig")
    assertEquals(shapes.map(shape => scala.util.Try(ProofOfWork.solve(shape)).failed.toOption.map(_.getClass.getSimpleName)), shapes.as(Option("IllegalArgumentException")))
  }

  test("one challenge id spent in one scope stays open in another") {
    val other = proofs.challenge("tenant-b", id, now, 5.minutes, eight)
    for {
      spent <- SpentProofs.inMemory[IO]
      _ <- proofs.check(spent, "tenant-a", answer(fresh), now)
      second <- proofs.check(spent, "tenant-b", answer(other), now)
    } yield assert(second.isRight, second)
  }

  test("a refused answer spends nothing") {
    for {
      spent <- SpentProofs.inMemory[IO]
      early <- proofs.check(spent, "tenant-b", answer(fresh), now)
      later <- proofs.check(spent, "tenant-a", answer(fresh), now)
    } yield assertEquals((early, later.isRight), (Left(ProofRefusal.Forged), true))
  }

  test("the memory store forgets spent ids once they expire") {
    for {
      spent <- SpentProofs.inMemory[IO]
      _ <- spent.spend("tenant-a", Solved(id, now), now.minusSeconds(1))
      kept <- spent.size
      _ <- spent.spend("tenant-a", Solved(UUID.randomUUID(), now.plusSeconds(60)), now)
      after <- spent.size
    } yield assertEquals((kept, after), (1, 1))
  }
}
