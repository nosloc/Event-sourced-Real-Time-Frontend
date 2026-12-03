package prototype.server.eventfeed

import scala.concurrent.duration.*

import cats.effect.{Fiber, IO, Resource}
import cats.effect.testing.scalatest.AsyncIOSpec

import prototype.api.*
import prototype.server.App
import prototype.server.config.FaultsConfig
import prototype.server.faults.FaultInjection
import prototype.server.support.{PostgresSuite, TestApp}
import prototype.shared.{StreamHeartbeat, StreamOpened}

import persistent4s.postgres.PostgresConfig

import org.http4s.{Method, Request, Uri}
import org.scalatest.flatspec.AsyncFlatSpec
import org.scalatest.matchers.should.Matchers
import smithy4s.Blob
import smithy4s.json.Json

/** The live stream of new events, on a real Postgres in Docker: the event feed
  * projection publishes each event, the stream sends those published after it
  * opened. Each company created writes exactly one event, and on a fresh
  * database the first one is at position 1. Docker must be running.
  */
class EventFeedSpec
    extends AsyncFlatSpec
    with AsyncIOSpec
    with Matchers
    with PostgresSuite:

  private val address = Address("Example Street", "1", "Exampleville", "VD")

  private def createCompany(app: App.Services, name: String): IO[Unit] =
    app.companies.createCompany(name, address).void

  // Started in the background; the pause lets the stream subscribe before the
  // test writes the events it expects
  private def opened[A](read: IO[A]): IO[Fiber[IO, Throwable, A]] =
    read.timeout(10.seconds).start <* IO.sleep(500.millis)

  private def firstEvents(
      app: App.Services,
      count: Int
  ): IO[List[EventMessage]] =
    app.eventFeed.stream
      .collect { case Some(message) => message }
      .take(count.toLong)
      .compile
      .toList

  // A heartbeat every 100 ms instead of every `StreamHeartbeat.Period`, and
  // the faults on
  private def withFastHeartbeats(
      postgres: PostgresConfig
  ): Resource[IO, App.Services] =
    App.makeWithConfig(
      TestApp.config(postgres).copy(faults = FaultsConfig(enabled = true)),
      heartbeatPeriod = 100.millis
    )

  // The response's messages, up to the first heartbeat that `until` accepts:
  // each one as its event type (none for a stored event) and its data
  private def messagesUntil(app: App.Services)(
      until: Heartbeat => Boolean
  ): IO[List[(Option[String], String)]] =
    app.routes.orNotFound
      .run(streamRequest)
      .flatMap(
        _.body
          .through(fs2.text.utf8.decode)
          .through(fs2.text.lines)
          .split(_.isEmpty)
          .map(_.toList)
          .filter(_.nonEmpty)
          .map(lines =>
            (
              lines.collectFirst {
                case line if line.startsWith("event: ") =>
                  line.stripPrefix("event: ")
              },
              lines.collect {
                case line if line.startsWith("data: ") =>
                  line.stripPrefix("data: ")
              }.mkString
            )
          )
          .takeThrough((eventType, data) =>
            !(eventType.contains(StreamHeartbeat.EventType) &&
              Json.read[Heartbeat](Blob(data)).exists(until))
          )
          .compile
          .toList
      )

  private def heartbeatsIn(
      messages: List[(Option[String], String)]
  ): List[Heartbeat] =
    messages.collect { case (Some(StreamHeartbeat.EventType), data) =>
      Json.read[Heartbeat](Blob(data)).toOption
    }.flatten

  private val streamRequest: Request[IO] =
    Request[IO](Method.GET, Uri.unsafeFromString("/api/events/stream"))

  // The first event of the response after the StreamOpened message: all its
  // lines (an event ends at a blank line; http4s writes `data:` before `id:`).
  // Heartbeats are skipped
  private def firstMessage(
      app: App.Services,
      request: Request[IO]
  ): IO[List[String]] =
    app.routes.orNotFound
      .run(request)
      .flatMap(
        _.body
          .through(fs2.text.utf8.decode)
          .through(fs2.text.lines)
          .split(_.isEmpty)
          .map(_.toList)
          .filter(_.nonEmpty)
          .filterNot(_.contains(s"event: ${StreamHeartbeat.EventType}"))
          .drop(1)
          .take(1)
          .compile
          .lastOrError
      )

  "The event feed" should "deliver an event written after the stream opens" in {
    freshDatabase.use { postgres =>
      TestApp.make(postgres).use { app =>
        for
          stream <- opened(firstEvents(app, count = 1))
          _ <- createCompany(app, "Clinic A")
          events <- stream.joinWithNever
        yield
          events.map(_.eventType) shouldBe List("CompanyCreated")
          events.head.payload should include("Clinic A")
      }
    }
  }

  it should "not send the events written before it opened" in {
    freshDatabase.use { postgres =>
      TestApp.make(postgres).use { app =>
        for
          _ <- createCompany(app, "Clinic A")
          _ <- createCompany(app, "Clinic B")
          // Lets the projection publish them before the stream opens
          _ <- IO.sleep(1.second)
          stream <- opened(firstEvents(app, count = 1))
          _ <- createCompany(app, "Clinic C")
          events <- stream.joinWithNever
        yield events.map(_.cursor.position) shouldBe List(3L)
      }
    }
  }

  it should "send the event's cursor, with no SSE id" in {
    freshDatabase.use { postgres =>
      TestApp.make(postgres).use { app =>
        for
          message <- opened(firstMessage(app, streamRequest))
          _ <- createCompany(app, "Clinic A")
          lines <- message.joinWithNever
          data = lines.collect {
            case line if line.startsWith("data: ") => line.stripPrefix("data: ")
          }
          message <- IO.fromEither(Json.read[EventMessage](Blob(data.mkString)))
        yield
          lines.filter(_.startsWith("id")) shouldBe empty
          message.cursor.position shouldBe 1L
          message.eventType shouldBe "CompanyCreated"
      }
    }
  }
  it should "send heartbeats with the store's head" in {
    freshDatabase.use { postgres =>
      withFastHeartbeats(postgres).use { app =>
        for
          _ <- createCompany(app, "Clinic A")
          _ <- createCompany(app, "Clinic B")
          head <- app.eventStore.getHeadPosition().map(_.position)
          messages <- messagesUntil(app)(_.head == head).timeout(10.seconds)
        yield
          head shouldBe 2L
          heartbeatsIn(messages).last.head shouldBe head
      }
    }
  }

  it should "keep sending heartbeats while the feed is stalled" in {
    freshDatabase.use { postgres =>
      withFastHeartbeats(postgres).use { app =>
        for
          _ <- app.faults.set(FaultInjection.none.copy(feedStalled = true))
          stream <- opened(messagesUntil(app)(_.head >= 1L))
          _ <- createCompany(app, "Clinic A")
          messages <- stream.joinWithNever
        yield
          // The heartbeat saw the event the feed holds back
          heartbeatsIn(messages).last.head shouldBe 1L
          messages.map(_._1) should not contain None
          messages.head._1 shouldBe Some(StreamOpened.EventType)
      }
    }
  }
end EventFeedSpec
