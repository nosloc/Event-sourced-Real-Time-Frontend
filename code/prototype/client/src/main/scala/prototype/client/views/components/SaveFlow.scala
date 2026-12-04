package prototype.client.views.components

import scala.concurrent.duration.{DurationInt, FiniteDuration}

import cats.effect.IO

import prototype.api.Cursor
import prototype.client.{Api, ErrorMessages}
import prototype.client.Api.ApiCall

import com.raquo.laminar.api.L.*

/** A form's save as phases, from the submit to the change shown. */
object SaveFlow:

  /** How long a change may take to show before the form says so */
  final val lateTimeout: FiniteDuration = 5.seconds

  /** Whether a saved change is shown yet */
  enum SavedState:

    /** Saved, not shown yet */
    case Waiting

    /** The page shows the change */
    case Shown

    /** Not shown after `lateTimeout`: still on its way */
    case Late

  /** The phases of each save. A new submit replaces the previous save, its wait
    * and its timer. Every step stays a signal, so no first value is lost: the
    * change may already show when the answer arrives.
    *
    * @param submits
    *   what the user sends, one per submit
    * @param save
    *   the command: its answer's cursor, or `None` when there is nothing to
    *   wait for
    * @param shown
    *   whether the page shows every event up to a cursor (a source's `reached`)
    */
  def apply[A](
      submits: EventStream[A],
      save: A => IO[Option[Cursor]],
      shown: Cursor => Signal[Boolean]
  ): EventStream[FormPhase] =
    submits.flatMapSwitch(submitted =>
      ApiCall
        .fromIOCallSimple(save(submitted))
        .stateS
        .flatMapSwitch {
          case Api.Loading      => Signal.fromValue(FormPhase.Sending)
          case Api.Error(error) =>
            Signal.fromValue(
              FormPhase.Error(ErrorMessages.errorToMessage(error))
            )
          case Api.Success(None)         => Signal.fromValue(FormPhase.Done)
          case Api.Success(Some(cursor)) =>
            saveStatus(shown(cursor)).map {
              case SavedState.Shown   => FormPhase.Done
              case SavedState.Late    => FormPhase.Late
              case SavedState.Waiting => FormPhase.WaitingToShow
            }
        }
    )

  /** `Shown` as soon as `shown` is true, `Late` if `timeout` passes first,
    * `Waiting` meanwhile. The delay starts when the result is first read.
    *
    * @param shown
    *   whether the page shows the change (a source's `reached`)
    */
  def saveStatus(
      shown: Signal[Boolean],
      timeout: FiniteDuration = lateTimeout
  ): Signal[SavedState] =
    val late = EventStream.delay(timeout.toMillis.toInt, true).toSignal(false)
    shown.combineWith(late).map { (shown, late) =>
      if shown then SavedState.Shown
      else if late then SavedState.Late
      else SavedState.Waiting
    }
