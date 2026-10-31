package kots.web

import munit.ScalaCheckSuite
import org.scalacheck.Gen
import org.scalacheck.Prop.forAll

class ProofChallengeSuite extends ScalaCheckSuite {

  private val id = ProofVectors.Id

  private def parsed(text: String): ProofChallenge = ProofChallenge.parse(text).fold(fail(_), identity)

  private def texts(bits: Gen[Int]): Gen[(String, Int)] = for {
    uuid <- Gen.uuid
    expiry <- Gen.choose(0L, 4102444800L)
    difficulty <- bits
    signature <- Gen.stringOfN(43, Gen.alphaNumChar)
  } yield (s"$uuid.$expiry.$difficulty.$signature", difficulty)

  property("a challenge of 1 to 32 bits is read once and written back as it was") {
    forAll(texts(Gen.choose(1, 32))) { case (text, bits) =>
      ProofChallenge.parse(text).map(read => (read.text, read.difficulty.bits)) == Right((text, bits))
    }
  }

  property("a challenge outside 1 to 32 bits is refused when read") {
    forAll(texts(Gen.oneOf(Gen.choose(-64, 0), Gen.choose(33, 4096)))) { case (text, _) => ProofChallenge.parse(text).isLeft }
  }

  property("an answer is read back as its challenge and its nonce") {
    forAll(texts(Gen.choose(1, 32)), Gen.choose(0L, Long.MaxValue)) { case ((text, _), place) =>
      val nonce = ProofChallenge.nonce(place)
      ProofChallenge.read(parsed(text).answer(nonce)).map(read => (read.challenge.text, read.nonce)) == Some((text, nonce))
    }
  }

  test("a challenge of the wrong shape is refused when read") {
    val shapes = List("", "a.b.c", "x.1.8.sig", s"$id.x.8.sig", s"$id.1.eight.sig", s"$id.1.0.sig", s"$id.1.33.sig", s"$id.1.8", s"$id.1.8.sig.more")
    assertEquals(shapes.filter(ProofChallenge.parse(_).isRight), Nil)
  }

  test("an answer of the wrong shape is not read") {
    val challenge = ProofVectors.All.head.challenge
    val shapes = List("", "no-colon", s"$challenge:", s"$challenge:NOT-BASE36", s"$challenge:${"a" * 33}", "a.b.c:1", s"$id.1.99.sig:1")
    assertEquals(shapes.flatMap(ProofChallenge.read), Nil)
  }

  test("the known challenges are read with their id, expiry and bits") {
    val read = ProofVectors.All.map(known => parsed(known.challenge)).map(c => (c.id.toString, c.expiry, c.difficulty.bits))
    assertEquals(read, ProofVectors.All.map(known => (id, ProofVectors.Expiry, known.bits)))
  }

  test("the search order is the place in base 36") {
    assertEquals(List(0L, 35L, 36L, 870L, 84926L).map(ProofChallenge.nonce), List("0", "z", "10", "o6", "1tj2"))
    assertEquals(ProofVectors.All.map(known => ProofChallenge.nonce(known.place)), ProofVectors.All.map(_.nonce))
  }

  test("zero bits are counted from the first byte to the first set bit") {
    val counted = List[Array[Byte]](Array[Byte](-128, 0), Array[Byte](1, -1), Array[Byte](0, -128), Array[Byte](0, 64), Array[Byte](0, 16), Array[Byte](0, 0, -128, 0), Array[Byte](0, 0, 64), Array[Byte](0, 0))
      .map(ProofChallenge.zeroBits)
    assertEquals(counted, List(0, 7, 8, 9, 11, 16, 17, 16))
  }

  test("a digest meets a challenge from its bits on, and not one bit below") {
    val nine = parsed(s"$id.1.9.sig")
    assertEquals(List[Array[Byte]](Array[Byte](0, 64), Array[Byte](0, 32), Array[Byte](0, -128)).map(nine.meets), List(true, true, false))
  }
}
