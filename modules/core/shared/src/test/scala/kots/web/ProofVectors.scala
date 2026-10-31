package kots.web

/** Challenges of a known key, each with the nonce the search finds first. */
object ProofVectors {

  final case class Known(bits: Int, signature: String, nonce: String, place: Long) {
    def challenge: String = s"$Id.$Expiry.$bits.$signature"
  }

  val Key = "instance key"
  val Scope = "tenant-a"
  val Id = "3f2504e0-4f89-41d3-9a0c-0305e82c3301"
  val Expiry = 1796983500L

  val All: List[Known] = List(
    Known(12, "LbJS30PB1OiLPT_LOdC4vRG1NLxHrXKw2FATAYsaZ-0", "o6", 870L),
    Known(16, "oqVeey4LjIUSvW8RSlQx4TaJ_4KwEPMpz6M0-SefuIM", "1tj2", 84926L),
  )
}
