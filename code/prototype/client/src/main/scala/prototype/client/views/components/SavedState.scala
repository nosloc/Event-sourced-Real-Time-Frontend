package prototype.client.views.components

import scala.concurrent.duration.{DurationInt, FiniteDuration}

import com.raquo.laminar.api.L.*

/** Whether a saved change is shown yet, for a form that waits for it. */
object SavedState:

  /** How long a change may take to show before the form says so */
  final val lateTimeout: FiniteDuration = 5.seconds

  enum State:

    /** Saved, not shown yet */
    case Waiting

    /** The page shows the change */
    case Shown

    /** Not shown after `lateTimeout`: still on its way */
    case Late

  /** `Shown` as soon as `shown` is true, `Late` if `timeout` passes first,
    * `Waiting` meanwhile. The delay starts when the result is first read.
    *
    * @param shown
    *   whether the page shows the change (a source's `reached`)
    */
  def saveStatus(
      shown: Signal[Boolean],
      timeout: FiniteDuration = lateTimeout
  ): Signal[State] =
    val late = EventStream.delay(timeout.toMillis.toInt, true).toSignal(false)
    shown.combineWith(late).map { (shown, late) =>
      if shown then State.Shown
      else if late then State.Late
      else State.Waiting
    }
