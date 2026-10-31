package kots.web

/** Why a request path is not served from the static root. */
sealed trait PathRefusal extends Product with Serializable

object PathRefusal {
  case object Empty extends PathRefusal
  case object Traversal extends PathRefusal
  case object Separator extends PathRefusal
  case object Nul extends PathRefusal
  case object Encoded extends PathRefusal
  case object Hidden extends PathRefusal
}
