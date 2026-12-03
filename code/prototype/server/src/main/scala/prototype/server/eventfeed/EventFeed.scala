package prototype.server.eventfeed

import scala.concurrent.duration.FiniteDuration

import cats.effect.{IO, Ref, Resource}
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
  * @param readHeartbeat
  *   a heartbeat with the store's head read now
  * @param latest
  *   a shared reference to the latest heartbeat read, updated every heartbeat
  */
final class EventFeed(
    codec: EventCodec[PrototypeEvent],
    published: Topic[IO, EventEnvelope[PrototypeEvent]],
    readHeartbeat: IO[Heartbeat],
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

  /** A heartbeat read now, for a stream that just subscribed: its head covers
    * every event the stream will not send.
    */
  def openingHeartbeat: IO[Heartbeat] = readHeartbeat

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
    * all the streams. A read that fails, or takes more than half a period,
    * still sends a heartbeat, without a head: the heartbeat proves the link, so
    * a database problem must not look like a dead link.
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
    // The head, or none after half a period. A query a stuck database holds
    // cannot be cancelled (the driver finishes its exchange first), so it is
    // left to end on its own, then runs `ended`, rather than waited for
    def readHead(ended: IO[Unit]): IO[Option[Long]] =
      eventStore
        .currentRevision(EventFilter())
        .guarantee(ended)
        .timeoutAndForget(period / 2)
        .map(Some(_))
        .handleErrorWith(error =>
          logger.warn(error)("The store's head could not be read").as(None)
        )
    def heartbeat(head: IO[Option[Long]]): IO[Heartbeat] =
      (head, IO.realTimeInstant).mapN((head, now) =>
        Heartbeat(at = Timestamp.fromInstant(now), head = head)
      )
    for
      latest <- heartbeat(readHead(IO.unit))
        .flatMap(SignallingRef.of[IO, Heartbeat])
        .toResource
      // At most one shared read at a time: while one is held up, the next
      // heartbeats go out without a head instead of piling up queries
      reading <- Ref.of[IO, Boolean](false).toResource
      sharedRead = reading
        .getAndSet(true)
        .flatMap(held =>
          if held then IO.pure(None) else readHead(reading.set(false))
        )
      _ <- Stream
        .awakeEvery[IO](period)
        .evalMap(_ => heartbeat(sharedRead).flatMap(latest.set))
        .compile
        .drain
        .background
    yield EventFeed(codec, published, heartbeat(readHead(IO.unit)), latest)
end EventFeed
