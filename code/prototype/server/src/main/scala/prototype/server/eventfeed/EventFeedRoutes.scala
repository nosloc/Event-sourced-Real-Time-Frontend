package prototype.server.eventfeed

import cats.effect.{Deferred, IO}

import prototype.api.{
  EventMessage,
  Heartbeat
}
import prototype.server.livedata.LiveDefinitionPatterns
import prototype.server.subscription.Pattern
import prototype.shared.{StreamHeartbeat, StreamOpened}
import prototype.shared.livedata.LiveDefinition

import org.http4s.{HttpRoutes, ServerSentEvent}
import org.http4s.dsl.io.*
import smithy4s.json.Json

/** `GET /api/events/stream`: `StreamOpened` once subscribed, a `Heartbeat` read
  * after it, then the new events (without ids) and a `Heartbeat` every
  * `StreamHeartbeat.Period`. Not authenticated: `EventSource` cannot send the
  * bearer token.
  *
  * Each query parameter names a live definition (`LiveDefinition.toPair`); the
  * stream sends only the events one of them needs. Without parameters, it sends
  * every event. A malformed parameter answers 400 with the errors.
  */
object EventFeedRoutes:

  /** @param streamWait
    *   runs before each message (the "stall the streams" fault)
    */
  def apply(feed: EventFeed, streamWait: IO[Unit] = IO.unit): HttpRoutes[IO] =
    HttpRoutes.of[IO] { case req @ GET -> Root / "api" / "events" / "stream" =>
      val (errors, requested) =
        req.uri.query.pairs.toList.partitionMap(LiveDefinition.fromPair)
      // No parameter: every event, as before
      val definitions =
        if requested.isEmpty then List(LiveDefinition.Everything) else requested
      if errors.nonEmpty then BadRequest(errors.mkString(", "))
      else
        Ok(
          messages(
            feed,
            definitions.flatMap(LiveDefinitionPatterns.patternsOf),
            streamWait
          )
        )

    }

  private def messages(
      feed: EventFeed,
      patterns: List[Pattern[EventMessage]],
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
        case Some(message) if patterns.exists(_.matches(message)) =>
          fs2.Stream.emit(
            ServerSentEvent(data = Some(Json.writeBlob(message).toUTF8String))
          )
        case Some(_) => fs2.Stream.empty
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
