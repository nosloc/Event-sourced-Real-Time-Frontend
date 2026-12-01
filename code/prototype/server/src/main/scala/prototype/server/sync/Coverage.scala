package prototype.server.sync

import scala.math.Ordering.Implicits.infixOrderingOps

import cats.effect.IO
import cats.syntax.all.*

import prototype.api.Cursor
import prototype.shared.events.PrototypeEvent

import persistent4s.{EventFilter, EventStore, ProjectionCheckpoint, ReadCursor}

/** Tells whether read models have applied every event up to a cursor.
  *
  * @param eventStore
  *   where the delivery of the cursor and the next handled event after a
  *   checkpoint are read
  * @param checkpoints
  *   where the projections' checkpoints are read
  */
final class Coverage(
    eventStore: EventStore[IO, PrototypeEvent],
    checkpoints: ProjectionCheckpoint[IO]
):

  /** Whether these read models have applied every event up to `after`.
    *
    * @param readModels
    *   the read models a value is computed from
    * @param after
    *   the cursor the value must cover
    * @return
    *   `Covered` when every event up to `after` is covered, not covered
    *   otherwise (`NotDelivered` or `Behind`)
    */
  def check(readModels: List[ReadModel])(after: Cursor): IO[Coverage.Verdict] =
    val target = ReadCursor(after.commitGroup, after.position)
    delivered(target).flatMap { isDelivered =>
      if !isDelivered then IO.pure(Coverage.Verdict.NotDelivered)
      else
        readModels
          .parTraverse(readModel =>
            covers(readModel, target).map(readModel -> _)
          )
          .map(_.collect { case (readModel, false) => readModel })
          .map {
            case Nil    => Coverage.Verdict.Covered
            case behind => Coverage.Verdict.Behind(behind)
          }
    }

  /** Whether the store has delivered up to a cursor.
    *
    * @param target
    *   the cursor to check
    * @return
    *   true when an event at or after `target` is deliverable, and always for
    *   `ReadCursor.Start`, which comes before every event
    */
  private def delivered(target: ReadCursor): IO[Boolean] =
    if target <= ReadCursor.Start then IO.pure(true)
    else
      eventStore
        .readForProjection(
          ReadCursor(target.commitGroup, target.globalPosition - 1),
          EventFilter(),
          1
        )
        .map(_.events.nonEmpty)

  /** Whether a read model has applied its handled events up to a cursor.
    *
    * @param readModel
    *   the read model to check, by its name and its handled types
    * @param target
    *   the cursor it must cover
    * @return
    *   true when the first handled event after its checkpoint, if any, is above
    *   `target`
    */
  private def covers(readModel: ReadModel, target: ReadCursor): IO[Boolean] =
    for
      checkpoint <- checkpoints
        .load(readModel.name)
        .map(_.fold(ReadCursor.Start)(_.cursor))
      next <- eventStore.readForProjection(
        checkpoint,
        EventFilter(eventTypes = readModel.handled),
        1
      )
    yield next.events.headOption.forall(_.metadata.cursor > target)

object Coverage:

  /** What `Coverage.check` found. */
  enum Verdict:
    /** Every event up to the cursor is in the value, for good */
    case Covered

    /** The store has delivered nothing at or after the cursor yet */
    case NotDelivered

    /** These read models have not applied every event up to the cursor yet */
    case Behind(readModels: List[ReadModel])
