package prototype.client.appointments

import prototype.api.*
import prototype.client.Api
import prototype.client.live.{LiveData, LiveFeed, ReplayedLiveData, Same}
import prototype.shared.appointment.*
import prototype.shared.livedata.LiveDefinition

import com.raquo.laminar.api.L.*

/** A company's appointments, replayed in the browser. The snapshot holds every
  * appointment the events bring (an event does not say which company it belongs
  * to); the value shows only those with one of the company's therapists.
  */
object LiveAppointmentsForCompany:
  // Its name in the trace
  val name: String = "company appointments"

  // The live data it asks the stream for, for one company
  val liveDef: String => LiveDefinition =
    LiveDefinition.CompanyAppointments.apply

  def apply(
      feed: LiveFeed,
      companyIdS: Signal[CompanyId],
      companyTherapists: LiveData[List[Therapist]]
  ): LiveData[List[Appointment]] =
    new ReplayedLiveData[
      AppointmentOf.Company,
      List[Appointment],
      AppointmentEvent
    ](
      feed = feed,
      name = name,
      key = companyIdS.map(id => AppointmentOf.Company(id.value)),
      load = company =>
        Api.appointments
          .listCompanyAppointments(CompanyId(company.companyId))
          .map(response => (response.appointments, response.catchUp)),
      decode = AppointmentEventDecoder.decode,
      evolve = AppointmentListEvolve.evolve,
      same = Same.byId(_.appointmentId)
    )
      .combineWithFn(companyTherapists)((appointments, therapists) =>
        val therapistIds = therapists.map(_.therapistId).toSet
        appointments.filter(_.therapistIds.exists(therapistIds.contains))
      )
