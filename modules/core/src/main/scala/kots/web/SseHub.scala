package kots.web

import cats.effect.{Deferred, Ref, Temporal}
import cats.effect.std.Queue
import cats.syntax.all._
import fs2.Stream
import org.http4s.{Response, ServerSentEvent, Status}

/** Identity of one connected reader. */
final case class SubscriberId(value: Long) extends AnyVal

/** Fans events out to readers, each with a bounded buffer and a heartbeat. */
final class SseHub[F[_], A] private (
    config: SseConfig,
    encode: A => ServerSentEvent,
    state: Ref[F, SseHub.State[F]]
)(implicit F: Temporal[F]) {

  import SseHub._

  def publish(value: A): F[Unit] = {
    val event = encode(value)
    state.get.flatMap(_.readers.toList.traverse_ { case (id, reader) => offer(id, reader, event) })
  }

  def subscribers: F[Int] = state.get.map(_.readers.size)

  def subscribe: Stream[F, ServerSentEvent] =
    Stream
      .bracket(register)(id => state.update(_.without(id)))
      .flatMap(reader => stream(reader))

  def response(implicit encoder: org.http4s.EntityEncoder[F, Stream[F, ServerSentEvent]]): Response[F] =
    Response[F](Status.Ok).withEntity(subscribe)

  private def register: F[SubscriberId] =
    for {
      queue <- Queue.bounded[F, ServerSentEvent](config.buffer)
      closed <- Deferred[F, Unit]
      id <- state.modify { current =>
        val id = SubscriberId(current.next)
        (current.copy(next = current.next + 1, readers = current.readers.updated(id, Reader(queue, closed))), id)
      }
    } yield id

  private def stream(id: SubscriberId): Stream[F, ServerSentEvent] =
    Stream.eval(state.get.map(_.readers.get(id))).unNone.flatMap { reader =>
      Stream
        .fromQueueUnterminated(reader.queue, 1)
        .keepAlive(config.heartbeat, F.pure(Heartbeat))
        .interruptWhen(reader.closed.get.attempt)
    }

  private def offer(id: SubscriberId, reader: Reader[F], event: ServerSentEvent): F[Unit] =
    reader.queue.tryOffer(event).flatMap { accepted =>
      if (accepted) F.unit
      else
        config.onFull match {
          case SlowReaderPolicy.DropNewest => F.unit
          case SlowReaderPolicy.Close => state.update(_.without(id)) *> reader.closed.complete(()).void
        }
    }
}

object SseHub {

  private val Heartbeat: ServerSentEvent = ServerSentEvent(comment = Some("heartbeat"))

  final private[web] case class Reader[F[_]](queue: Queue[F, ServerSentEvent], closed: Deferred[F, Unit])

  final private[web] case class State[F[_]](next: Long, readers: Map[SubscriberId, Reader[F]]) {
    def without(id: SubscriberId): State[F] = copy(readers = readers - id)
  }

  def create[F[_]: Temporal, A](config: SseConfig, encode: A => ServerSentEvent): F[SseHub[F, A]] =
    Ref.of[F, State[F]](State(0L, Map.empty)).map(new SseHub[F, A](config, encode, _))
}
