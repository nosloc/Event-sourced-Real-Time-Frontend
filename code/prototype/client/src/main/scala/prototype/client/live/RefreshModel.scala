package prototype.client.live

import scala.concurrent.duration.*
import scala.math.Ordering.Implicits.infixOrderingOps

import prototype.api.{Cursor, NotYetCovered}
import prototype.shared.Cursors
import prototype.shared.Cursors.given

object RefreshModel:

  /** The delay before the first retry of a load answered "not yet": short, a
    * retry is cheap (the server computes nothing until it covers the event)
    */
  val FirstRetryDelay: FiniteDuration = 100.millis

  /** The longest delay between two retries: the delay doubles up to it */
  val MaxRetryDelay: FiniteDuration = 2.seconds

  /** How many times a load is asked again for one event: about 11 s */
  val MaxRetries: Int = 9

  /** The delay before a retry.
    *
    * @param attempt
    *   the retry's number for its event, 1 for the first; 0 asks at once
    * @param jitter
    *   a random number in [0, 1): it spreads the delay by ±50 %, so that the
    *   tabs that got the same event do not retry together
    * @return
    *   `FirstRetryDelay` doubled at each attempt, at most `MaxRetryDelay`,
    *   then spread
    */
  def retryDelay(attempt: Int, jitter: Double): FiniteDuration =
    if attempt <= 0 then Duration.Zero
    else
      val doubled = FirstRetryDelay.toMillis << (attempt - 1).min(30)
      val base = doubled.min(MaxRetryDelay.toMillis)
      (base * (0.5 + jitter)).round.millis

  enum Input[+K, +A]:
    case Opened(key: K)
    case EventArrived(cursor: Cursor)
    case Loaded(key: K, value: A, cursor: Cursor)
    case NotYet(key: K)
    case Failed(key: K, error: Throwable)
    case KeyChanged(key: K)

  enum Phase:

    /** Nothing is happening */
    case Idle

    /** Waiting for an answer. While retrying, `after` stays: asking for a newer
      * event at once would chase the head of a lagging read model.
      *
      * @param after
      *   what the load asks the server to cover, none for a load from scratch
      * @param attempt
      *   how many times it was asked again after "not yet"
      * @param pending
      *   the highest cursor seen while the load is happening
      */
    case InFlight(after: Option[Cursor], attempt: Int, pending: Option[Cursor])

  /** What a step of the model decided: a load to launch, an event kept for the
    * next load, or the answer of a load. `RefreshedLiveData` runs the loads,
    * and records every outcome in the trace. Loads are numbered per live data.
    *
    * K is the type of the key, A is the type of the value.
    */
  enum Outcome[+K, +A]:
    // A load from scratch for `key` (stream opened, key changed): the loads
    // still in flight are dropped. `after` is the cursor of the value kept on
    // screen, if any, so that the answer is not refused as older than it
    case InitialLoad(key: K, after: Option[Cursor], loadNumber: Int)
    // A load launched at once for the event at `cursor`, its `after`
    case Load(key: K, cursor: Cursor, loadNumber: Int)
    // `servedBy` is the load that will cover the event
    case Batched(cursor: Cursor, servedBy: Int)
    // `value` is what is on screen after the answer
    case Answer(cursor: Cursor, loadNumber: Int, value: A)
    // An answer, and the load owed for the events batched meanwhile
    case AnswerAndLaunchPending(answer: Answer[K, A], load: Load[K, A])
    // The server answered load `notCovered` with "not yet": load `loadNumber`
    // asks again for `after`, once `retryDelay(attempt)` has passed
    case Retry(
        key: K,
        after: Cursor,
        attempt: Int,
        notCovered: Int,
        loadNumber: Int
    )
    // The load failed
    case Error(loadNumber: Int)
    // A failure, and the load owed for the events batched meanwhile
    case ErrorAndLaunchPending(error: Error[K, A], load: Load[K, A])

  /** The refresh model
    *
    * @param key
    *   the actual key (None at the start)
    * @param value
    *   the value displayed
    * @param loading
    *   true if a new value is being loaded
    * @param error
    *   the error that occurred
    * @param cursor
    *   the cursor of the currently displayed value
    * @param phase
    *   which phase the model is in
    * @param givenUpOn
    *   the event a load stopped asking for at `MaxRetries`: the next event asks
    *   for it again rather than for itself, which the read model reaches later
    */
  final case class State[K, A](
      key: Option[K],
      value: Option[A],
      loading: Boolean,
      error: Option[Throwable],
      cursor: Cursor,
      phase: Phase,
      loadNumber: Int,
      givenUpOn: Option[Cursor]
  )

  def initial[K, A]: State[K, A] =
    State(
      key = None,
      value = None,
      loading = false,
      error = None,
      cursor = Cursors.Start,
      phase = Phase.Idle,
      loadNumber = 0,
      givenUpOn = None
    )

  // What the model waits for: the running load's `after` and the events noted
  // meanwhile, or the event a load gave up on
  private def waitedFor(state: State[?, ?]): Option[Cursor] =
    state.phase match
      case Phase.Idle                         => state.givenUpOn
      case Phase.InFlight(after, _, pending) => newest(after, pending)

  // The newest of two cursors, if any
  private def newest(a: Option[Cursor], b: Option[Cursor]): Option[Cursor] =
    (a ++ b).maxOption(using Cursors.ordering)

  /** How the model evolves based on the current state and the input
    *
    * @param invalidatePrevious
    *   on a key change, whether the value gets invalidated
    * @param state
    *   the current state of the model
    * @param input
    *   the input that triggered the evolve
    *
    * @return
    *   the evolved state and what the step did, or None if nothing worth
    *   telling
    */
  def step[K, A](invalidatePrevious: (K, K) => Boolean)(
      state: State[K, A],
      input: Input[K, A]
  ): (State[K, A], Option[Outcome[K, A]]) =
    import Input.*
    val newLoadNumber = state.loadNumber + 1
    input match
      // The stream opened on a key the model does not have yet (the first
      // open): the same as a key change
      case Opened(key) if !state.key.contains(key) =>
        step(invalidatePrevious)(state, KeyChanged(key))

      // The reconnect case: events may have been missed while the stream was
      // closed, so a reload from scratch at once, whatever is running. It asks
      // for the value's cursor and the events the running load waited for
      case Opened(key) =>
        val after = newest(
          Option.when(state.value.nonEmpty)(state.cursor),
          waitedFor(state)
        )
        (
          state.copy(
            loading = true,
            error = None,
            phase = Phase.InFlight(after, 0, None),
            loadNumber = newLoadNumber,
            givenUpOn = None
          ),
          Some(Outcome.InitialLoad(key, after, newLoadNumber))
        )

      // When an event arrives, trigger a refresh or store it as pending
      case EventArrived(cursor) =>
        state.phase match
          case Phase.Idle =>
            (state.key, state.givenUpOn) match
              // After a load gave up: ask again for its event, this one noted.
              // The error stays until the answer
              case (Some(k), Some(after)) =>
                (
                  state.copy(
                    loading = true,
                    phase = Phase.InFlight(Some(after), 0, Some(cursor)),
                    loadNumber = newLoadNumber,
                    givenUpOn = None
                  ),
                  Some(Outcome.Load(k, after, newLoadNumber))
                )
              case (Some(k), None) =>
                (
                  state.copy(
                    loading = true,
                    error = None,
                    phase = Phase.InFlight(Some(cursor), 0, None),
                    loadNumber = newLoadNumber
                  ),
                  Some(Outcome.Load(k, cursor, newLoadNumber))
                )
              case (None, _) => (state, None)
          case inFlight @ Phase.InFlight(_, _, pendingOpt) =>
            val newPending = pendingOpt match
              case Some(p) => Cursors.ordering.max(p, cursor)
              case None    => cursor
            (
              state.copy(phase = inFlight.copy(pending = Some(newPending))),
              Some(Outcome.Batched(cursor, newLoadNumber))
            )

      // Ignore a result that doesn't match the current key
      case Loaded(key, _, _) if !state.key.contains(key) =>
        (state, None)

      // Ignore the result if in Idle, take the value otherwise.
      // Trigger the pending load if any, unless the answer already covers it
      case Loaded(key, value, cursor) =>
        // An answer older than the value on screen does not replace it, but
        // still ends the load
        val answered =
          if state.value.isEmpty || cursor >= state.cursor then
            state.copy(value = Some(value), error = None, cursor = cursor)
          else state.copy(error = None)
        // What is on screen after this answer: the new value, or the one kept
        // when the answer is older than it
        val shown = answered.value.getOrElse(value)
        state.phase match
          case Phase.Idle => (state, None)
          // Events batched meanwhile that the answer does not cover
          case Phase.InFlight(_, _, Some(newCursor))
              if newCursor > answered.cursor =>
            (
              answered.copy(
                loading = true,
                phase = Phase.InFlight(Some(newCursor), 0, None),
                loadNumber = newLoadNumber
              ),
              Some(
                Outcome.AnswerAndLaunchPending(
                  Outcome.Answer(cursor, state.loadNumber, shown),
                  Outcome.Load(key, newCursor, newLoadNumber)
                )
              )
            )
          // Nothing batched, or every event batched is already in the answer
          case Phase.InFlight(_, _, _) =>
            (
              answered.copy(loading = false, phase = Phase.Idle),
              Some(
                Outcome.Answer(cursor, state.loadNumber, shown)
              )
            )

      // Ignore a "not yet" that doesn't match the current key
      case NotYet(key) if !state.key.contains(key) => (state, None)

      // Ask again for the same event after `retryDelay`, keeping the events
      // seen meanwhile, until `MaxRetries`; then the error, as a failure
      case NotYet(key) =>
        state.phase match
          case Phase.Idle => (state, None)
          case Phase.InFlight(Some(after), attempt, pending)
              if attempt < MaxRetries =>
            (
              state.copy(
                phase = Phase.InFlight(Some(after), attempt + 1, pending),
                loadNumber = newLoadNumber
              ),
              Some(
                Outcome.Retry(
                  key,
                  after,
                  attempt + 1,
                  state.loadNumber,
                  newLoadNumber
                )
              )
            )
          // The cap reached: the error shown, the figures kept, and no retry
          // until the next event, which asks again for this one (asking for
          // the newest would chase the head; retrying on its own would never
          // end if the read model stopped)
          case Phase.InFlight(Some(after), _, _) =>
            (
              state.copy(
                loading = false,
                error = Some(NotYetCovered()),
                phase = Phase.Idle,
                givenUpOn = Some(after)
              ),
              Some(Outcome.Error(state.loadNumber))
            )
          // A load that asked for nothing: handled as a failed load whose
          // error is `NotYetCovered`, by the `Failed` case below
          case Phase.InFlight(None, _, _) =>
            step(invalidatePrevious)(state, Failed(key, NotYetCovered()))

      // Ignore failure if the key doesn't match the current one
      case Failed(key, _) if !state.key.contains(key) => (state, None)

      // Ignore the failure if in Idle,
      // Otherwise store the error and launch the pending refresh if any
      case Failed(key, error) =>
        state.phase match
          case Phase.Idle                 => (state, None)
          case Phase.InFlight(_, _, None) =>
            (
              state.copy(
                loading = false,
                error = Some(error),
                phase = Phase.Idle
              ),
              Some(Outcome.Error(state.loadNumber))
            )
          case Phase.InFlight(_, _, Some(newPending)) =>
            (
              state.copy(
                loading = true,
                error = Some(error),
                phase = Phase.InFlight(Some(newPending), 0, None),
                loadNumber = newLoadNumber
              ),
              Some(
                Outcome.ErrorAndLaunchPending(
                  Outcome.Error(state.loadNumber),
                  Outcome.Load(key, newPending, newLoadNumber)
                )
              )
            )
      // Launch a reload, and invalidate previous state if needed. It asks for
      // the cursor of a value kept on screen, so that the answer is not refused
      // as older than it, and for the events the running load waited for
      case KeyChanged(key) =>
        val kept =
          if state.key.exists(invalidatePrevious(_, key)) then None
          else state.value
        val after = newest(kept.map(_ => state.cursor), waitedFor(state))
        (
          state.copy(
            key = Some(key),
            value = kept,
            loading = true,
            error = None,
            phase = Phase.InFlight(after, 0, None),
            loadNumber = newLoadNumber,
            givenUpOn = None
          ),
          Some(Outcome.InitialLoad(key, after, newLoadNumber))
        )
  end step
end RefreshModel
