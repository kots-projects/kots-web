package kots.web

import scala.concurrent.duration.FiniteDuration

/** What happens to a reader whose buffer is full. */
sealed trait SlowReaderPolicy extends Product with Serializable

object SlowReaderPolicy {
  case object Close extends SlowReaderPolicy
  case object DropNewest extends SlowReaderPolicy
}

/** Per-reader buffer size, idle heartbeat interval and slow-reader policy. */
final class SseConfig private (val buffer: Int, val heartbeat: FiniteDuration, val onFull: SlowReaderPolicy)

object SseConfig {

  import scala.concurrent.duration._

  def of(buffer: Int, heartbeat: FiniteDuration, onFull: SlowReaderPolicy): Either[String, SseConfig] =
    if (buffer < 1) Left("buffer must be at least 1")
    else if (heartbeat <= Duration.Zero) Left("heartbeat must be positive")
    else Right(new SseConfig(buffer, heartbeat, onFull))

  val default: SseConfig = new SseConfig(256, 15.seconds, SlowReaderPolicy.Close)
}
