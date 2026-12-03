package prototype.client.live

import scala.concurrent.duration.*

import prototype.shared.StreamHeartbeat

/** The watchdog of the event stream, as a pure model: `LiveFeed` feeds it the
  * stream's signs of life and a tick every `CheckEvery`, and carries out its
  * outcomes. The link is broken when nothing came (no event, no heartbeat) for
  * `StreamHeartbeat.MissedPeriods` periods, or when the browser gave up on the
  * stream; it is then closed and reopened after a delay that grows with the
  * reopenings since the last opening.
  */
object StreamWatch:

  /** How often the watchdog looks. A hidden tab may look less often: the rule
    * compares times, so a late look still decides right.
    */
  val CheckEvery: FiniteDuration = 1.second

  /** The silence after which the link counts as broken */
  val MaxSilence: FiniteDuration =
    StreamHeartbeat.Period * StreamHeartbeat.MissedPeriods.toLong

  /** The longest wait before a reopening */
  val MaxReopenDelay: FiniteDuration = 60.seconds

  /** Whether the link counts as broken.
    *
    * @param lastHeardMillis
    *   when the stream last sent anything, or was opened (milliseconds)
    * @param nowMillis
    *   the time now (milliseconds)
    * @return
    *   true when nothing came for longer than `MaxSilence`
    */
  def silent(lastHeardMillis: Double, nowMillis: Double): Boolean =
    nowMillis - lastHeardMillis > MaxSilence.toMillis.toDouble

  /** The wait before a reopening.
    *
    * @param attempt
    *   the reopenings since the stream last opened, 0 for the first
    * @return
    *   1 s, doubled at each attempt, at most `MaxReopenDelay`
    */
  def reopenDelay(attempt: Int): FiniteDuration =
    (1.second * (1L << attempt.min(10))).min(MaxReopenDelay)

  enum Phase:

    /** The server confirmed the stream (`StreamOpened`) */
    case Opened

    /** A stream is opening: not confirmed yet */
    case WaitingOpen

    /** No stream: waiting before the next opening */
    case WaitingReopen

  /** @param lastHeardMillis
    *   when the stream last sent anything, or was opened (milliseconds)
    * @param attempt
    *   the reopenings since the stream last opened
    */
  final case class State(phase: Phase, lastHeardMillis: Double, attempt: Int)

  /** A stream opening at `nowMillis`, the first one of the mount */
  def initial(nowMillis: Double): State = State(Phase.WaitingOpen, nowMillis, 0)

  enum Input:

    /** The server confirmed the stream */
    case StreamOpened

    /** An event or a heartbeat came */
    case Arrived

    /** Time to look at the silence */
    case Tick

    /** The wait before a reopening is over */
    case WaitOver

    /** The browser gave up on the stream (closed, e.g. after a proxy's 502) */
    case GaveUp

  enum Outcome:

    /** Wait `delay` before opening again, closing the stream first if
      * `closeStream` (the browser already closed one it gave up on)
      */
    case WaitFor(delay: FiniteDuration, closeStream: Boolean)

    /** Open a new stream */
    case OpenNow

  /** The watchdog after one input.
    *
    * @param nowMillis
    *   the time of the input (milliseconds)
    * @return
    *   the new state, and what `LiveFeed` must do, if anything
    */
  def step(
      state: State,
      input: Input,
      nowMillis: Double
  ): (State, Option[Outcome]) =
    input match
      case Input.StreamOpened =>
        (
          state.copy(
            phase = Phase.Opened,
            lastHeardMillis = nowMillis,
            attempt = 0
          ),
          None
        )
      case Input.Arrived =>
        (
          state.copy(lastHeardMillis = nowMillis),
          None
        )
      case Input.Tick =>
        state.phase match
          case Phase.Opened | Phase.WaitingOpen
              if silent(state.lastHeardMillis, nowMillis) =>
            (
              state.copy(
                phase = Phase.WaitingReopen,
                attempt = state.attempt + 1
              ),
              Some(
                Outcome.WaitFor(reopenDelay(state.attempt), closeStream = true)
              )
            )
          case _ => (state, None)
      case Input.WaitOver =>
        if state.phase == Phase.WaitingReopen then
          (
            state.copy(phase = Phase.WaitingOpen, lastHeardMillis = nowMillis),
            Some(Outcome.OpenNow)
          )
        else (state, None)
      case Input.GaveUp =>
        state.phase match
          case Phase.Opened | Phase.WaitingOpen =>
            (
              state.copy(
                phase = Phase.WaitingReopen,
                attempt = state.attempt + 1
              ),
              Some(
                Outcome.WaitFor(reopenDelay(state.attempt), closeStream = false)
              )
            )
          case _ => (state, None)

end StreamWatch
