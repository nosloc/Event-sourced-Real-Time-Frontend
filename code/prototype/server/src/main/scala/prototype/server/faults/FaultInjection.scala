package prototype.server.faults

import scala.concurrent.duration.*

import cats.effect.{IO, Ref}

import prototype.api.{DelayMillis, Faults, ReadModel}

/** The faults the server injects on purpose, set from the Faults page. One per
  * server, in memory: a restart clears them. Each injection point reads its
  * fault when it runs (a request, an event), so a change applies to the next
  * one.
  *
  * Off (`enabled` false): no fault can be set, and the injection points add
  * nothing at all, not even a wait of 0.
  */
final class FaultInjection private (
    val enabled: Boolean,
    state: Ref[IO, Faults]
):

  def current: IO[Faults] = state.get

  /** Replaces every fault. */
  def set(faults: Faults): IO[Faults] = state.set(faults).as(faults)

  /** Added after a snapshot was read, before it is sent. */
  def snapshotDelay: IO[FiniteDuration] =
    current.map(_.snapshotDelayMillis.value.millis)

  /** Added before `readModel` applies each event. */
  def readModelDelay(readModel: ReadModel): IO[FiniteDuration] =
    current.map(FaultInjection.readModelDelay(_, readModel))

  /** What a read model runs before each event: its delay, or nothing when off.
    */
  def readModelWait(readModel: ReadModel): IO[Unit] =
    if enabled then readModelDelay(readModel).flatMap(IO.sleep) else IO.unit

  /** What an event stream runs before each message: waits while the streams are
    * stalled, nothing when off.
    */
  def streamWait: IO[Unit] = waitWhile(_.streamsStalled)

  /** What the feed runs before publishing each event: waits while the feed is
    * stalled, nothing when off.
    */
  def feedWait: IO[Unit] = waitWhile(_.feedStalled)

  // Checks again every `StallCheck` while the fault is on
  private def waitWhile(stalled: Faults => Boolean): IO[Unit] =
    if !enabled then IO.unit
    else
      current.flatMap(faults =>
        if stalled(faults) then
          IO.sleep(FaultInjection.StallCheck) *> waitWhile(stalled)
        else IO.unit
      )

object FaultInjection:

  /** No fault at all. */
  val none: Faults =
    Faults(DelayMillis(0), Nil, streamsStalled = false, feedStalled = false)

  /** How often a stalled stream or feed checks whether the fault is still on */
  val StallCheck: FiniteDuration = 200.millis

  def make(enabled: Boolean): IO[FaultInjection] =
    Ref.of[IO, Faults](none).map(new FaultInjection(enabled, _))

  /** The delay of one read model: none when it is not listed, the last entry
    * when it is listed twice.
    */
  def readModelDelay(faults: Faults, readModel: ReadModel): FiniteDuration =
    faults.readModelDelays
      .findLast(_.readModel == readModel)
      .fold(0)(_.delayMillis.value)
      .millis
end FaultInjection
