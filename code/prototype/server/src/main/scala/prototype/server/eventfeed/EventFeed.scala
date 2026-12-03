package prototype.server.eventfeed

import scala.concurrent.duration.FiniteDuration

import cats.effect.{IO, Resource}
import cats.syntax.all.*

import fs2.Stream
import fs2.concurrent.{SignallingRef, Topic}

import prototype.api.{EventMessage, Heartbeat}
import prototype.shared.StreamHeartbeat
import prototype.shared.events.PrototypeEvent

import persistent4s.{EventCodec, EventEnvelope, EventFilter, EventStore}

import org.typelevel.log4cats.slf4j.Slf4jLogger
import smithy4s.time.Timestamp

/** The new events, as the `EventFeedProjection` publishes them, and the
  * heartbeats of each stream.
  *
  * @param latest
  *   a shared reference to the latest heartbeat read, updated every heartbeat
  */
final class EventFeed(
    codec: EventCodec[PrototypeEvent],
    published: Topic[IO, EventEnvelope[PrototypeEvent]],
    latest: SignallingRef[IO, Heartbeat]
):

  /** Never ends on its own. Starts with a `None`, sent once the subscription is
    * in place, so no event published after it can be missed. Then one `Some`
    * per new event, in the order the projection delivers them.
    */
  def stream: Stream[IO, Option[EventMessage]] =
    Stream
      .resource(published.subscribeAwait(EventFeed.QueueSize))
      .flatMap(events =>
        Stream.emit(None)
          ++ events
            .evalMap(envelope =>
              IO.fromEither(EventMessages.from(envelope, codec))
            )
            .map(Some(_))
      )

  /** Each heartbeat of the shared reader from now on. A slow stream skips to
    * the newest one instead of holding the reader up.
    */
  def heartbeats: Stream[IO, Heartbeat] =
    latest.discrete.drop(1)
end EventFeed

object EventFeed:

  private val logger = Slf4jLogger.getLogger[IO]

  /** New events a stream may have waiting before the projection waits */
  val QueueSize: Int = 512

  /** The feed, with one reader of the store's head every heartbeat period for
    * all the streams. A failed read sends no heartbeat that period.
    *
    * @param period
    *   the time between two heartbeats (shorter in tests)
    */
  def make(
      codec: EventCodec[PrototypeEvent],
      published: Topic[IO, EventEnvelope[PrototypeEvent]],
      eventStore: EventStore[IO, PrototypeEvent],
      period: FiniteDuration = StreamHeartbeat.Period
  ): Resource[IO, EventFeed] =
    val readHeartbeat =
      (eventStore.currentRevision(EventFilter()), IO.realTimeInstant).mapN(
        (head, now) => Heartbeat(head, Timestamp.fromInstant(now))
      )
    for
      latest <- readHeartbeat
        .flatMap(SignallingRef.of[IO, Heartbeat])
        .toResource
      _ <- Stream
        .awakeEvery[IO](period)
        .evalMap(_ =>
          readHeartbeat
            .flatMap(latest.set)
            .handleErrorWith(error =>
              logger.warn(error)("The store's head could not be read")
            )
        )
        .compile
        .drain
        .background
    yield EventFeed(codec, published, latest)
end EventFeed
