package prototype.server.eventfeed

import cats.effect.IO

import fs2.concurrent.Topic

import prototype.shared.events.PrototypeEvent

import persistent4s.{EventEnvelope, EventTypeName, StatelessProjection}

/** Publishes every event to the open streams. `delay` runs before each event
  * (the "stall the feed" fault).
  */
final class EventFeedProjection(
    published: Topic[IO, EventEnvelope[PrototypeEvent]],
    delay: IO[Unit] = IO.unit
) extends StatelessProjection[IO, PrototypeEvent]:

  override def name: String = "event-feed-projection"

  override def filter: Set[EventTypeName] = Set.empty

  // The topic only closes when the server stops: nothing is waiting for the
  // event then, so a closed topic is not an error
  override def handle(event: EventEnvelope[PrototypeEvent]): IO[Unit] =
    delay *> published.publish1(event).void
