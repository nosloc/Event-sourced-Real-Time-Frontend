package prototype.server.livedata

import prototype.api.EventMessage
import prototype.server.core.therapist.domain.TherapistKey
import prototype.server.livedata.EventMessageKeys.given
import prototype.server.subscription.{Match, Pattern}
import prototype.shared.appointment.{
  AppointmentEvent,
  PrestationCreated,
  PrestationDeleted,
  PrestationStatusUpdated
}
import prototype.shared.company.CompanyEvent
import prototype.shared.dashboards.{
  ActivityDashboardEvents,
  BillingDashboardEvents,
  DirectoryDashboardEvents
}
import prototype.shared.events.EventType
import prototype.shared.livedata.LiveDefinition
import prototype.shared.patient.PatientEvent
import prototype.shared.therapist.TherapistEvent

/** The events each live definition needs, as patterns. */
object LiveDefinitionPatterns:

  // Prestation events are not tagged with a therapist, so they match any key
  private val prestationTypes: Set[String] = Set(
    EventType.nameOf[PrestationCreated],
    EventType.nameOf[PrestationStatusUpdated],
    EventType.nameOf[PrestationDeleted]
  )

  /** The patterns of a live definition: it needs an event when any of them
    * matches it.
    */
  def patternsOf(liveDef: LiveDefinition): List[Pattern[EventMessage]] =
    import LiveDefinition.*
    import Match.{All, AnyOf}
    liveDef match
      case Companies  => List(Pattern(AnyOf(CompanyEvent.types), All))
      case Therapists => List(Pattern(AnyOf(TherapistEvent.types), All))
      case Patients   => List(Pattern(AnyOf(PatientEvent.types), All))
      case Everything => List(Pattern(All, All))
      case TherapistAppointments(therapistId) =>
        List(
          Pattern(
            AnyOf(AppointmentEvent.types -- prestationTypes),
            AnyOf(Set(TherapistKey.from(therapistId)))
          ),
          Pattern(AnyOf(prestationTypes), All)
        )
      // No event names a company yet: every appointment
      case CompanyAppointments(_) =>
        List(
          Pattern(
            AnyOf(AppointmentEvent.types),
            All
          )
        )
      case BillingDashboard =>
        List(Pattern(AnyOf(BillingDashboardEvents.types), All))
      case ActivityDashboard =>
        List(Pattern(AnyOf(ActivityDashboardEvents.types), All))
      case DirectoryDashboard =>
        List(Pattern(AnyOf(DirectoryDashboardEvents.types), All))
    end match
  end patternsOf
end LiveDefinitionPatterns
