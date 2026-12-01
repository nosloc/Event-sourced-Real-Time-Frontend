package prototype.server.core.dashboards

import cats.effect.{IO, Resource}

import prototype.server.core.appointment.persistence.{
  AppointmentProjection,
  AppointmentRepository
}
import prototype.server.core.therapist.persistence.{
  TherapistProjection,
  TherapistRepository
}
import prototype.shared.dashboards.{
  ActivityDashboardEvents,
  BillingDashboardEvents,
  DirectoryDashboardEvents
}

import persistent4s.postgres.{PostgresSchema, PostgresSessions}

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Every event type a dashboard reloads on is applied by one of the read models
  * it is computed from. Otherwise a reload with `after` on such an event would
  * wait for a read model that never applies it. Only the projections' filters
  * are read: their repositories are built on a pool that fails when used.
  */
class DashboardTriggerTypesSpec extends AnyFlatSpec with Matchers:

  private val sessions = PostgresSessions(
    Resource.eval(
      IO.raiseError(AssertionError("The filters must not access the database"))
    ),
    PostgresSchema.Public
  )

  // What the dashboards' read models apply: the therapists and the appointments
  private val handled: Set[String] =
    (TherapistProjection(TherapistRepository.make(sessions)).filter ++
      AppointmentProjection(AppointmentRepository.make(sessions)).filter)
      .map(_.value)

  "Every dashboard" should "reload only on event types its read models apply" in {
    ActivityDashboardEvents.types.diff(handled) shouldBe empty
    DirectoryDashboardEvents.types.diff(handled) shouldBe empty
    BillingDashboardEvents.types.diff(handled) shouldBe empty
  }
