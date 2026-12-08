package prototype.server.sync

import java.util.UUID

import cats.effect.{IO, Ref}
import cats.effect.testing.scalatest.AsyncIOSpec
import cats.syntax.all.*

import prototype.api.{AppointmentType, Cursor, Role}
import prototype.server.support.InMemoryEventStore
import prototype.shared.appointment.{
  AppointmentCreated,
  AppointmentState,
  TherapistAddedToAppointment
}
import prototype.shared.events.PrototypeEvent
import prototype.shared.therapist.TherapistCreated

import persistent4s.{
  EventTypeName,
  PendingEvent,
  ProjectionCheckpoint,
  ProjectionCheckpointState,
  ReadCursor
}

import org.scalatest.flatspec.AsyncFlatSpec
import org.scalatest.matchers.should.Matchers

/** The coverage check on the in-memory event store: every event is in commit
  * group 0, and the n-th appended is at position n. Each case sets the read
  * models' checkpoints by hand.
  */
class CoverageSpec extends AsyncFlatSpec with AsyncIOSpec with Matchers:

  private val therapists = ReadModel(
    "therapists",
    eventTypes = Set(EventTypeName.of[TherapistCreated]),
    handled = Set(EventTypeName.of[TherapistCreated])
  )

  // As the real one: a load also sends the "added to" events, which the
  // projection skips
  private val appointments = ReadModel(
    "appointments",
    eventTypes = Set(
      EventTypeName.of[AppointmentCreated],
      EventTypeName.of[TherapistAddedToAppointment]
    ),
    handled = Set(EventTypeName.of[AppointmentCreated])
  )

  private def therapist(trigram: String): TherapistCreated =
    TherapistCreated(trigram, "First", "Last", UUID.randomUUID(), Role.PSYCHOLOGIST)

  private def appointment: AppointmentCreated =
    AppointmentCreated(UUID.randomUUID(), List("arb"), Nil, AppointmentType.INDIVIDUAL, 0L, 3600L)

  private def addedTo: TherapistAddedToAppointment =
    val id = UUID.randomUUID()
    TherapistAddedToAppointment(
      id,
      "mdp",
      AppointmentState(id, List("arb", "mdp"), Nil, AppointmentType.INDIVIDUAL, 0L, 3600L, prestations = Nil)
    )

  /** Checkpoints set by hand, by read model name and position (commit group
    * 0); a read model without one is at the start. Counts the loads.
    */
  private final class Checkpoints(positions: Map[String, Long], loads: Ref[IO, Int])
      extends ProjectionCheckpoint[IO]:

    override def load(projectionName: String): IO[Option[ProjectionCheckpointState]] =
      loads.update(_ + 1).as(
        positions
          .get(projectionName)
          .map(position =>
            ProjectionCheckpointState(projectionName, ReadCursor(0L, position), running = true, error = None)
          )
      )

    override def save(projectionCheckpointState: ProjectionCheckpointState): IO[Unit] = IO.unit

    override def loadAll(): IO[List[ProjectionCheckpointState]] = IO.pure(Nil)

  // Appends the events one by one, so the n-th is at position n
  private def storeWith(events: PrototypeEvent*): IO[InMemoryEventStore[PrototypeEvent]] =
    InMemoryEventStore.make[PrototypeEvent].flatTap(store =>
      events.toList.traverse_(event =>
        store.appendUnchecked(
          List(PendingEvent(event, Set.empty, EventTypeName.fromInstance(event), isExternal = false))
        )
      )
    )

  /** Checks `readModels` against the event at `after`, with these checkpoints;
    * also gives how many checkpoints were loaded
    */
  private def check(
      events: List[PrototypeEvent],
      checkpoints: Map[String, Long],
      readModels: List[ReadModel],
      after: Cursor
  ): IO[(Coverage.Verdict, Int)] =
    for
      store <- storeWith(events*)
      loads <- Ref.of[IO, Int](0)
      verdict <- Coverage(store, Checkpoints(checkpoints, loads)).check(readModels)(after)
      loaded <- loads.get
    yield (verdict, loaded)

  private def at(position: Long): Cursor = Cursor(0L, position)

  "The coverage check" should "cover a cursor for a read model that is up to date, whatever the events after its checkpoint" in {
    // The therapists' checkpoint stays on their last event (2), below the cursor
    check(
      List(therapist("arb"), therapist("mdp"), appointment),
      Map("therapists" -> 2L),
      List(therapists),
      at(3L)
    ).asserting(_._1 shouldBe Coverage.Verdict.Covered)
  }

  it should "cover a cursor on an event type the read model does not handle" in {
    check(
      List(therapist("arb"), appointment),
      Map("therapists" -> 1L),
      List(therapists),
      at(2L)
    ).asserting(_._1 shouldBe Coverage.Verdict.Covered)
  }

  it should "find a read model behind when one of its events at or below the cursor is not applied" in {
    check(
      List(appointment, appointment),
      Map("appointments" -> 1L),
      List(appointments),
      at(2L)
    ).asserting(_._1 shouldBe Coverage.Verdict.Behind(List(appointments)))
  }

  it should "not wait for a read model's events above the cursor" in {
    check(
      List(appointment, therapist("arb"), appointment),
      Map("appointments" -> 1L),
      List(appointments),
      at(2L)
    ).asserting(_._1 shouldBe Coverage.Verdict.Covered)
  }

  it should "not wait for an event the projection skips, even when a load sends it" in {
    check(
      List(appointment, addedTo),
      Map("appointments" -> 1L),
      List(appointments),
      at(2L)
    ).asserting(_._1 shouldBe Coverage.Verdict.Covered)
  }

  it should "name only the read models that are behind" in {
    // The appointments read model has no checkpoint yet: it is at the start
    check(
      List(therapist("arb"), appointment),
      Map("therapists" -> 1L),
      List(therapists, appointments),
      at(2L)
    ).asserting(_._1 shouldBe Coverage.Verdict.Behind(List(appointments)))
  }

  it should "not cover a cursor the store has not delivered, without loading any checkpoint" in {
    check(
      List(therapist("arb")),
      Map("therapists" -> 1L),
      List(therapists),
      at(99L)
    ).asserting(_ shouldBe (Coverage.Verdict.NotDelivered, 0))
  }

  it should "count the last delivered event itself as delivered" in {
    check(
      List(therapist("arb"), appointment),
      Map("therapists" -> 1L, "appointments" -> 2L),
      List(therapists, appointments),
      at(2L)
    ).asserting(_._1 shouldBe Coverage.Verdict.Covered)
  }

  it should "always cover the start, even on an empty store" in {
    check(Nil, Map.empty, List(therapists, appointments), Cursor(0L, -1L))
      .asserting(_._1 shouldBe Coverage.Verdict.Covered)
  }
