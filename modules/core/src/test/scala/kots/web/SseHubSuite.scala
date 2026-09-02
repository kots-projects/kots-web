package kots.web

import cats.effect.{Deferred, IO}
import cats.effect.testkit.TestControl
import cats.syntax.all._
import munit.CatsEffectSuite
import org.http4s.ServerSentEvent
import org.http4s.headers.`Content-Type`
import org.http4s.MediaType

import scala.concurrent.duration._

final class SseHubSuite extends CatsEffectSuite {

  private def config(buffer: Int, policy: SlowReaderPolicy): SseConfig =
    SseConfig.of(buffer, 15.seconds, policy).fold(sys.error, identity)

  private def hub(buffer: Int, policy: SlowReaderPolicy): IO[SseHub[IO, Int]] =
    SseHub.create[IO, Int](config(buffer, policy), n => ServerSentEvent(data = Some(n.toString)))

  private def data(hub: SseHub[IO, Int]) = hub.subscribe.map(_.data).unNone

  private val settle = IO.sleep(1.milli)

  private def publishAll(hub: SseHub[IO, Int], count: Int): IO[Unit] =
    (1 to count).toList.traverse_(n => hub.publish(n) *> settle)

  test("a stalled reader that is closed leaves the others unaffected") {
    TestControl.executeEmbed(for {
      h <- hub(2, SlowReaderPolicy.Close)
      stalled <- h.subscribe.evalMap(_ => IO.never).compile.drain.start
      fast <- data(h).take(10).compile.toList.start
      _ <- settle
      before <- h.subscribers
      _ <- publishAll(h, 9)
      after <- h.subscribers
      _ <- h.publish(10)
      received <- fast.joinWithNever
      _ <- stalled.cancel
    } yield {
      assertEquals(before, 2)
      assertEquals(received, (1 to 10).toList.map(_.toString))
      assertEquals(after, 1)
    })
  }

  test("a stalled reader that is dropped keeps its place and the oldest events") {
    TestControl.executeEmbed(for {
      h <- hub(2, SlowReaderPolicy.DropNewest)
      gate <- Deferred[IO, Unit]
      slow <- data(h).evalTap(_ => gate.get).take(3).compile.toList.start
      fast <- data(h).take(10).compile.toList.start
      _ <- settle
      _ <- publishAll(h, 9)
      after <- h.subscribers
      _ <- h.publish(10)
      _ <- gate.complete(())
      kept <- slow.joinWithNever
      received <- fast.joinWithNever
    } yield {
      assertEquals(after, 2)
      assertEquals(kept, List("1", "2", "3"))
      assertEquals(received, (1 to 10).toList.map(_.toString))
    })
  }

  test("an idle stream receives a heartbeat comment at the interval") {
    TestControl.executeEmbed(for {
      h <- hub(2, SlowReaderPolicy.Close)
      timed <- h.subscribe.take(2).compile.toList.timed
    } yield {
      val (elapsed, beats) = timed
      assertEquals(beats.map(_.comment), List(Some("heartbeat"), Some("heartbeat")))
      assertEquals(elapsed, 30.seconds)
    })
  }

  test("a reader that leaves is forgotten") {
    TestControl.executeEmbed(for {
      h <- hub(2, SlowReaderPolicy.Close)
      reader <- data(h).take(1).compile.toList.start
      _ <- settle
      _ <- h.publish(1)
      _ <- reader.joinWithNever
      _ <- settle
      left <- h.subscribers
    } yield assertEquals(left, 0))
  }

  test("the response is an event stream carrying the published event") {
    TestControl.executeEmbed(for {
      h <- hub(2, SlowReaderPolicy.Close)
      response = h.response
      body <- response.bodyText.take(1).compile.string.start
      _ <- settle
      _ <- h.publish(7)
      text <- body.joinWithNever
    } yield {
      assertEquals(response.headers.get[`Content-Type`].map(_.mediaType), Some(MediaType.`text/event-stream`))
      assert(text.contains("data: 7"), text)
    })
  }

  test("a buffer below one is refused") {
    assert(SseConfig.of(0, 15.seconds, SlowReaderPolicy.Close).isLeft)
  }

  test("a heartbeat interval of zero is refused") {
    assert(SseConfig.of(8, 0.seconds, SlowReaderPolicy.Close).isLeft)
  }

  test("the default configuration is valid") {
    assertEquals(SseConfig.default.buffer, 256)
    assertEquals(SseConfig.default.heartbeat, 15.seconds)
    assertEquals(SseConfig.default.onFull, SlowReaderPolicy.Close)
  }
}
