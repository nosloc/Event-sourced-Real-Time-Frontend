package prototype.server.eventfeed

import cats.effect.{Deferred, IO}

import prototype.api.Heartbeat
import prototype.shared.{StreamHeartbeat, StreamOpened}

import org.http4s.{HttpRoutes, ServerSentEvent}
import org.http4s.dsl.io.*
import smithy4s.json.Json

/** `GET /api/events/stream`: `StreamOpened` once subscribed, a `Heartbeat` read
  * after it, then the new events (without ids) and a `Heartbeat` every
  * `StreamHeartbeat.Period`. Not authenticated: `EventSource` cannot send the
  * bearer token.
  */
object EventFeedRoutes:

  /** @param streamWait
    *   runs before each message (the "stall the streams" fault)
    */
  def apply(feed: EventFeed, streamWait: IO[Unit] = IO.unit): HttpRoutes[IO] =
    HttpRoutes.of[IO] { case GET -> Root / "api" / "events" / "stream" =>
      Ok(messages(feed, streamWait))
    }

  private def messages(
      feed: EventFeed,
      streamWait: IO[Unit]
  ): fs2.Stream[IO, ServerSentEvent] =
    fs2.Stream.eval(Deferred[IO, Unit]).flatMap { opened =>
      // The opening, then a heartbeat whose head is read after the
      // subscription: the first head the browser sees covers every event the
      // stream will not send
      val events = feed.stream.flatMap {
        case None =>
          fs2.Stream.emit(
            ServerSentEvent(
              eventType = Some(StreamOpened.EventType),
              data = Some(StreamOpened.Data)
            )
          ) ++ fs2.Stream.eval(feed.openingHeartbeat).map(heartbeatEvent)
            // Sends nothing: lets the shared heartbeats start
            ++ fs2.Stream.exec(opened.complete(()).void)
        case Some(message) =>
          fs2.Stream.emit(
            ServerSentEvent(data = Some(Json.writeBlob(message).toUTF8String))
          )
      }
      // The shared heartbeats only after that one: none can come first
      val heartbeats =
        fs2.Stream.exec(opened.get) ++ feed.heartbeats.map(heartbeatEvent)
      events.merge(heartbeats).evalTap(_ => streamWait)
    }

  private def heartbeatEvent(heartbeat: Heartbeat): ServerSentEvent =
    ServerSentEvent(
      eventType = Some(StreamHeartbeat.EventType),
      data = Some(Json.writeBlob(heartbeat).toUTF8String)
    )
end EventFeedRoutes
