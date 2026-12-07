package prototype.client.live

import scala.math.Ordering.Implicits.infixOrderingOps

import prototype.api.Cursor
import prototype.shared.Cursors
import prototype.shared.Cursors.given

object LiveModel:

  /** What can change the state of a live value: an event received, the stream
    * closing, or a load of its snapshot that starts (because the stream opened,
    * or for another reason), succeeds or fails.
    *
    * K is the type of the key, A is the type of the value, E is the type of the
    * event
    */
  enum Input[+K, +A, +E]:
    // The client received an event from the server
    case Received(cursor: Cursor, event: E)
    // The stream closed: events are missed until it reopens
    case Closed
    // A load of the snapshot for this key has started because the stream
    // opened (the first opening or a reconnect): the events it misses come
    // after its head, on the stream, so its snapshot can lift `behind`
    case Opened(key: K)
    // A load of the snapshot for this key has started for another reason (a
    // key change, a refetch), maybe while the stream is closed: its snapshot
    // lifts `behind` only if the stream has reopened since it last closed
    case Started(key: K)
    // The snapshot for this key arrived, with the events its read model had not
    // saved yet (`catchUp`): together, complete up to `head`
    case Loaded(key: K, value: A, catchUp: List[E], head: Cursor)
    // The load of the snapshot failed
    case Failed(key: K, error: Throwable)

  /** `tail`: the events held back since the current load started (the last
    * `MaxTailSize`); earlier ones are in its snapshot or catch-up.
    * `highestDiscarded`: the highest cursor dropped from it since then.
    * `refetches`: the snapshots of the current key rejected in a row for that
    * reason.
    *
    * `behind`: the value may miss events (stream closed or load started, no
    * snapshot accepted since), so events only go to the tail.
    * `reopenedSinceClosed`: the stream opened and has not closed since, so a
    * snapshot loaded now misses no event the stream will not send, and lifts
    * `behind`. False until the first opening.
    */
  final case class State[K, A, E](
      value: Option[A],
      key: Option[K],
      cursor: Cursor,
      tail: Vector[(Cursor, E)],
      highestDiscarded: Option[Cursor],
      refetches: Int,
      behind: Boolean,
      reopenedSinceClosed: Boolean,
      loading: Boolean,
      error: Option[Throwable]
  ):
    // A rejected snapshot leaves the value behind, so `!behind` covers it
    def applyIncomingEvent = !behind

  def initial[K, A, E]: State[K, A, E] =
    State(
      value = None,
      key = None,
      cursor = Cursors.Start,
      tail = Vector.empty,
      highestDiscarded = None,
      refetches = 0,
      behind = false,
      reopenedSinceClosed = false,
      loading = false,
      error = None
    )

  val MaxTailSize = 256

  def step[K, A, E](
      evolve: (K, A, E) => A
  )(state: State[K, A, E], input: Input[K, A, E]): State[K, A, E] =
    import Input.*

    // A load starts, for either reason: behind until a snapshot is accepted.
    // The tail starts empty: its head covers what came before
    def startSnapshotLoad(askedKey: K): State[K, A, E] =
      if state.key.contains(askedKey) then
        state.copy(
          tail = Vector.empty,
          highestDiscarded = None,
          behind = true,
          loading = true,
          error = None
        )
      else
        // A new key: nothing shown yet, and the old cursor was the old key's
        state.copy(
          value = None,
          key = Some(askedKey),
          cursor = Cursors.Start,
          tail = Vector.empty,
          highestDiscarded = None,
          refetches = 0,
          behind = true,
          loading = true,
          error = None
        )

    input match
      case Received(cursor, event) =>
        (state.key, state.value) match
          case (Some(key), Some(value))
              if cursor > state.cursor && state.applyIncomingEvent =>
            val newValue = evolve(key, value, event)
            state.copy(value = Some(newValue), cursor = cursor)
          case _ =>
            // Not applied: behind (a load, a closed stream or a failed load),
            // nothing shown yet, or already in the value. Held back: the most
            // recent events, in the order received
            val (discarded, newTail) =
              (state.tail :+ (cursor -> event)).splitAt(
                state.tail.size + 1 - MaxTailSize
              )
            state.copy(
              tail = newTail,
              highestDiscarded =
                (state.highestDiscarded ++ discarded.map(_._1)).maxOption
            )

      case Closed =>
        state.copy(behind = true, reopenedSinceClosed = false)

      case Opened(key) =>
        startSnapshotLoad(key).copy(reopenedSinceClosed = true)
      case Started(key) =>
        startSnapshotLoad(key)
      case Loaded(key, snapshot, catchUp, head) =>
        if !state.key.contains(key) then
          state // Ignore a late load for a key that was already replaced by another one
        else
          val value = catchUp.foldLeft(snapshot)((v, e) => evolve(key, v, e))
          if state.highestDiscarded.exists(_ > head) || head < state.cursor then
            // Events after the head were dropped, so it cannot be completed, or
            // it is older than the value (never shown: the value never goes
            // back). Show it only if newer, freeze the value and ask for a new
            // load
            val (newValue, newCursor) =
              if state.cursor < head then (Some(value), head)
              else (state.value, state.cursor)
            state.copy(
              refetches = state.refetches + 1,
              loading = true,
              value = newValue,
              cursor = newCursor
            )
          else
            // The events kept aside at or below the head are already in it
            val eventsAfterHead =
              state.tail.filter(_._1 > head)
            val newCursor =
              eventsAfterHead.map(_._1).maxOption.getOrElse(head)
            val newValue =
              eventsAfterHead.map(_._2).foldLeft(value) { case (v, e) =>
                evolve(key, v, e)
              }
            // Still behind if the stream has not reopened since it last
            // closed (it closed during this load, or the load started while
            // it was closed). The tail is in the value now
            state.copy(
              value = Some(newValue),
              cursor = newCursor,
              tail = Vector.empty,
              highestDiscarded = None,
              refetches = 0,
              behind = !state.reopenedSinceClosed,
              loading = false,
              error = None
            )
      // Stays behind: frozen, with the error shown
      case Failed(key, error) =>
        if !state.key.contains(key) then
          state // Ignore a late load for a key that was already replaced by another one
        else state.copy(loading = false, error = Some(error))

end LiveModel
