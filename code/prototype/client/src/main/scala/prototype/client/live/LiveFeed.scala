package prototype.client.live

import scala.scalajs.js

import prototype.api.{Cursor, EventMessage, Heartbeat}
import prototype.shared.{Cursors, StreamHeartbeat, StreamOpened}

import com.raquo.laminar.api.L.*
import org.scalajs.dom
import smithy4s.Blob
import smithy4s.json.Json

/** The server's stream of new events, open while the element is mounted. Its
  * messages go to one bus, in the order received: `Opened` once the server is
  * subscribed, then one `Event` per stored event, and `Closed` when the
  * connection drops. The browser then reconnects on its own and sends `Opened`
  * again. A watchdog (`StreamWatch`, built at each mount) closes and reopens
  * the stream when nothing comes for too long, heartbeats included, or when the
  * browser gave up.
  *
  * One feed is shared by every live data of a page, and they can be built at
  * any time: `isOpenS` tells whether the stream is open now, and `openings`
  * fires once at start if it already is, then on each `Opened`, so a live data
  * built after the stream opened still loads.
  *
  * The stream asks for the live data in `pairs` (query parameters, see
  * `LiveDefinition.toPair`), and reopens when they change.
  */
final class LiveFeed(pairs: Signal[List[(String, Option[String])]]):
  import LiveFeed.*

  // The real time event bus
  private val messages: EventBus[FeedMessage] = new EventBus[FeedMessage]
  val events: EventStream[FeedMessage] = messages.events
  // The last stream opened, until the watchdog closes it
  private val source: Var[Option[dom.EventSource]] = Var(None)

  // Whether the server confirmed the stream (`StreamOpened`) and nothing
  // dropped it since
  private val isOpenVar: Var[Boolean] = Var(false)
  val isOpenS: Signal[Boolean] = isOpenVar.signal
  // The highest position received, -1 before the first event: compared with
  // the store's head (a position). Not the last: a late commit has a lower one
  val highestPositionS: Signal[Long] =
    events
      .collect { case FeedMessage.Event(message) => message.cursor.position }
      .scanLeft(-1L)(_ max _)

  // The cursor of the last event received, none before the first one. The
  // stream delivers in delivery order, so it is the newest one
  private val lastCursorVar: Var[Option[Cursor]] = Var(None)
  def lastCursor: Option[Cursor] = lastCursorVar.now()
  // The cursor of the last event handed to the sources, any type. Derived from
  // `events`, so it moves in the same transaction as the sources' models
  val deliveredS: Signal[Cursor] =
    events
      .collect { case FeedMessage.Event(message) => message.cursor }
      .toSignal(Cursors.Start)

  // The position of the last event received, -1 before the first one: the
  // event a step of the trace belongs to
  val lastReceivedPositionS: Signal[Long] =
    events
      .collect { case FeedMessage.Event(message) => message.cursor.position }
      .toSignal(-1L)

  // Records the steps of each event, for the step-by-step mode
  val tracer: Tracer = new Tracer

  // The heartbeats received, each with the store's head
  private val heartbeatBus: EventBus[Heartbeat] = new EventBus[Heartbeat]

  // One check per heartbeat: the store's head, or a failure when the server
  // could not read it. None when the stream closes
  private val headChecks: EventStream[Option[Either[Throwable, Long]]] =
    EventStream.merge(
      heartbeatBus.events.map(heartbeat =>
        heartbeat.head match
          case Some(head) => Some(Right(head))
          case None       => Some(Left(HeadNotRead))
      ),
      isOpenS.changes.filter(open => !open).mapTo(None)
    )

  // What the stream and the wait tell the watchdog
  private val watchInputs: EventBus[StreamWatch.Input] =
    new EventBus[StreamWatch.Input]

  // The watchdog's inputs: the bus, and a tick every `CheckEvery`
  private val connectionInputs: EventStream[StreamWatch.Input] =
    EventStream.merge(
      watchInputs.events,
      EventStream
        .periodic(StreamWatch.CheckEvery.toMillis.toInt)
        .mapTo(StreamWatch.Input.Tick)
    )

  // Where the feed is in relation to the store's head, as `StreamStatus`.
  val streamStatusS: Signal[StreamStatus] =
    headChecks
      .withCurrentValueOf(highestPositionS)
      .scanLeft(StreamCheck.initial)((check, next) =>
        val (head, lastReceived) = next
        StreamCheck.step(check, head, lastReceived)
      )
      .map(_.status)

  def bind(): Mod[HtmlElement] =
    Seq(
      onMountUnmountCallback(
        mount = ctx => {
          given Owner = ctx.owner
          // The stream's URL for the current pairs, for as long as it is
          // mounted: each opening reads it
          val urls = pairs.map(urlOf).distinct.observe
          source.set(Some(open(urls.now())))
          // A change reopens an open stream. While the watchdog waits, its
          // next opening reads the new URL
          urls.changes.foreach(url =>
            if source.now().isDefined then reopen(url)
          )
          val outcomes = watchOutcomes()
          outcomes.foreach(carryOut(_, urls))
          // Wait before a reopening, ends with this mount
          outcomes
            .collect { case StreamWatch.Outcome.WaitFor(delay, _) =>
              delay
            }
            .flatMapSwitch(delay => EventStream.delay(delay.toMillis.toInt))
            .foreach(_ => watchInputs.emit(StreamWatch.Input.WaitOver))
        },
        unmount = _ => {
          isOpenVar.set(false)
          messages.emit(FeedMessage.Closed)
          source.now().foreach(_.close())
          source.set(None)
        }
      ),
      // A wait reads `deliveredS` at any time, and a stopped signal keeps an
      // old value: it runs for as long as the feed is mounted
      deliveredS --> Observer.empty
    )
  end bind

  // The wall clock: a laptop sleep counts as silence
  private def nowMillis(): Double = js.Date.now()

  private def open(url: String): dom.EventSource =
    val opened = new dom.EventSource(url)
    opened.onmessage = event =>
      watchInputs.emit(StreamWatch.Input.Arrived)
      Json.read[EventMessage](Blob(event.data.toString)) match
        case Right(message) =>
          tracer.record(
            TraceStep.Kind.Received(message.eventType, message.payload),
            message.cursor.position
          )
          lastCursorVar.set(Some(message.cursor))
          messages.emit(FeedMessage.Event(message))
          tracer.record(TraceStep.Kind.Ended, message.cursor.position)
        case Left(error) =>
          dom.console.warn(
            s"Stream message not decoded: ${error.getMessage}"
          )
    opened.addEventListener(
      StreamOpened.EventType,
      (_: dom.Event) => {
        watchInputs.emit(StreamWatch.Input.StreamOpened)
        isOpenVar.set(true)
        messages.emit(FeedMessage.Opened)
      }
    )
    opened.addEventListener(
      StreamHeartbeat.EventType,
      (event: dom.MessageEvent) => {
        watchInputs.emit(StreamWatch.Input.Arrived)
        Json.read[Heartbeat](Blob(event.data.toString)) match
          case Right(heartbeat) => heartbeatBus.emit(heartbeat)
          case Left(error)      =>
            dom.console.warn(s"Heartbeat not decoded: ${error.getMessage}")
      }
    )
    opened.onerror = _ => {
      isOpenVar.set(false)
      messages.emit(FeedMessage.Closed)
      // CLOSED: the browser gave up; CONNECTING: it retries on its own
      if opened.readyState == dom.EventSource.CLOSED then
        watchInputs.emit(StreamWatch.Input.GaveUp)
    }
    opened

  // Closes the stream and opens it again: the live data reload on `Opened`
  private def reopen(url: String): Unit =
    source.now().foreach(_.close())
    isOpenVar.set(false)
    messages.emit(FeedMessage.Closed)
    source.set(Some(open(url)))

  // Fires once at start if the stream is already open, then on each `Opened`
  def openings: EventStream[Unit] =
    EventStream
      .unit()
      .filterWith(isOpenS)
      .mergeWith(events.collect { case FeedMessage.Opened =>
        ()
      })
  end openings

  // A fresh watchdog for one mount: its own state, starting now
  private def watchOutcomes(): EventStream[StreamWatch.Outcome] =
    connectionInputs
      .scanLeft(
        (StreamWatch.initial(nowMillis()), Option.empty[StreamWatch.Outcome])
      ) { case ((state, _), input) =>
        StreamWatch.step(state, input, nowMillis())
      }
      .changes
      .collect { case (_, Some(outcome)) => outcome }

  // Carries out what the watchdog decided
  private def carryOut(
      outcome: StreamWatch.Outcome,
      urls: StrictSignal[String]
  ): Unit =
    import StreamWatch.Outcome.*
    outcome match
      case WaitFor(_, closeStream) =>
        if closeStream then
          source.now().foreach(_.close())
          source.set(None)
          isOpenVar.set(false)
          messages.emit(FeedMessage.Closed)
      case OpenNow =>
        source.set(Some(open(urls.now())))

end LiveFeed

object LiveFeed:

  /** A heartbeat without a head: the server could not read it */
  private val HeadNotRead =
    new Exception("The server could not read the store's head")

  enum FeedMessage:
    case Opened
    case Event(message: EventMessage)
    case Closed

  val sseURL = "/api/events/stream"

  /** The stream's URL for these query parameters, a missing value written empty
    */
  def urlOf(pairs: List[(String, Option[String])]): String =
    if pairs.isEmpty then sseURL
    else
      val query = new dom.URLSearchParams()
      pairs.foreach((name, value) => query.append(name, value.getOrElse("")))
      s"$sseURL?$query"

  /** Whether the browser keeps up with the store, as `streamStatusS` shows it.
    */
  enum StreamStatus:
    case NotChecked
    case Closed
    case UpToDate(head: Long)
    case Behind(head: Long, received: Long)
    case Ahead(head: Long, received: Long)
    case CheckFailed(error: Throwable, failures: Int, last: StreamStatus)

  /** What the checks remember between two answers. */
  final case class StreamCheck(firstHead: Option[Long], status: StreamStatus)

  object StreamCheck:
    val initial: StreamCheck = StreamCheck(None, StreamStatus.NotChecked)

    def step(
        check: StreamCheck,
        head: Option[Either[Throwable, Long]],
        lastReceived: Long
    ): StreamCheck =
      head match
        // the stream is closed: the first check after it reopens starts
        // from the head again (the events missed meanwhile are not sent, and
        // the sources reload on the reopening)
        case None =>
          StreamCheck(None, StreamStatus.Closed)
        case Some(Left(error)) =>
          val (failures, last) = check.status match
            case StreamStatus.CheckFailed(_, failures, last) =>
              (failures + 1, last)
            case other => (1, other)
          check.copy(status = StreamStatus.CheckFailed(error, failures, last))
        case Some(Right(head)) =>
          val firstHead = check.firstHead.getOrElse(head)
          val received = lastReceived.max(firstHead)
          val status =
            if received == head then StreamStatus.UpToDate(head)
            else if received < head then StreamStatus.Behind(head, received)
            else
              check.status match
                case StreamStatus.Ahead(_, _) =>
                  StreamStatus.Ahead(head, received)
                // Ahead once may be an event stored while the head was read:
                // it counts from the second check in a row
                case previous => previous
          StreamCheck(Some(firstHead), status)
  end StreamCheck
end LiveFeed
