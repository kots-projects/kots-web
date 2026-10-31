package kots.web

import munit.FunSuite

import java.nio.charset.StandardCharsets.UTF_8
import scala.concurrent.ExecutionContext

class ProofSolverSuite extends FunSuite {

  private implicit val context: ExecutionContext = munitExecutionContext

  private def parsed(text: String): ProofChallenge = ProofChallenge.parse(text).fold(fail(_), identity)

  private def digest: ProofSolver.Digest = ProofSolver.platform.getOrElse(fail("no platform digest"))

  private val small = parsed(s"${ProofVectors.Id}.1.6.sig")

  test("the platform digest of a known text is its published digest") {
    digest("abc".getBytes(UTF_8)).map { bytes =>
      assertEquals(bytes.map(b => f"${b & 0xff}%02x").mkString, "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad")
    }
  }

  ProofVectors.All.foreach { known =>
    test(s"the solver finds the known nonce of the known challenge of ${known.bits} bits") {
      ProofSolver.solve(parsed(known.challenge)).map(assertEquals(_, known.nonce))
    }
  }

  test("an answer the solver finds at a small difficulty meets its challenge") {
    ProofSolver.solve(small).flatMap(nonce => digest(small.input(nonce))).map(bytes => assert(small.meets(bytes)))
  }

  test("a range holding no answer finds none, and the place of the answer finds it") {
    val known = ProofVectors.All.head
    val challenge = parsed(known.challenge)
    ProofSolver.search(challenge, digest, 0L, 32).zip(ProofSolver.search(challenge, digest, known.place, 1)).map { found =>
      assertEquals(found, (Option.empty[String], Option(known.nonce)))
    }
  }

  test("without a digest the solver fails with the named error") {
    ProofSolver.solve(small, None).failed.map(error => assertEquals(error, DigestUnavailable: Throwable))
  }
}
