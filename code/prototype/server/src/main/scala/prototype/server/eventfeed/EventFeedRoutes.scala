package prototype.server.eventfeed

import cats.effect.IO

import prototype.api.Heartbeat
import prototype.shared.{StreamHeartbeat, StreamOpened}

import org.http4s.{HttpRoutes, ServerSentEvent}
import org.http4s.dsl.io.*
import smithy4s.json.Json

/** `GET /api/events/stream`: `StreamOpened` once subscribed, then the new
  * events (without ids) and a `Heartbeat` every `StreamHeartbeat.Period`. Not
  * authenticated: `EventSource` cannot send the bearer token.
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
    val events = feed.stream
      .map {
        case None =>
          ServerSentEvent(
            eventType = Some(StreamOpened.EventType),
            data = Some(StreamOpened.Data)
          )
        case Some(message) =>
          ServerSentEvent(data = Some(Json.writeBlob(message).toUTF8String))
      }
    events.merge(feed.heartbeats.map(heartbeatEvent)).evalTap(_ => streamWait)

  private def heartbeatEvent(heartbeat: Heartbeat): ServerSentEvent =
    ServerSentEvent(
      eventType = Some(StreamHeartbeat.EventType),
      data = Some(Json.writeBlob(heartbeat).toUTF8String)
    )
end EventFeedRoutes
