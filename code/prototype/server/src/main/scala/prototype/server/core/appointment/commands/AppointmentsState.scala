package prototype.server.core.appointment.commands

import java.util.UUID

import prototype.api.{AppointmentType, PrestationStatus}
import prototype.shared.appointment.{
  AppointmentCreated,
  AppointmentDeleted,
  AppointmentState,
  AppointmentUpdated,
  PatientAddedToAppointment,
  PrestationCreated,
  PrestationDeleted,
  PrestationRow,
  PrestationStatusUpdated,
  TherapistAddedToAppointment
}

/** What an existing appointment looks like in the history read (times in epoch
  * milliseconds, as in the events).
  *
  * `prestations`: in the order created. Their events carry the appointment's
  * tag, not the people's, so only a handler scoped by the appointment reads
  * them (`UpdateAppointment`, for the appointment it updates, so the people it
  * adds receive them); elsewhere they are what the added-to events carried, or
  * none.
  */
final case class AppointmentSlot(
    therapistIds: Set[String],
    patientIds: Set[UUID],
    apptType: AppointmentType,
    start: Long,
    end: Long,
    prestations: List[PrestationRow] = Nil
)

/** What the appointment handlers know from the history they read: the
  * therapists and patients that exist, and the live appointments by id. Who is
  * busy is not stored: it is derived from the appointments when a command is
  * decided.
  */
final case class AppointmentsState(
    foundTherapists: Set[String],
    foundPatients: Set[UUID],
    appointments: Map[UUID, AppointmentSlot] = Map.empty
):

  def exists(id: UUID): Boolean = appointments.contains(id)

  // Return overlapping appointments, ignoring the one with the given id if any
  private def overlapping(
      start: Long,
      end: Long,
      ignoring: Option[UUID]
  ): Iterable[AppointmentSlot] =
    appointments.collect {
      case (id, slot)
          if !ignoring.contains(id) && slot.start < end && start < slot.end =>
        slot
    }

  // Return Therapists with overlapping appointments, ignoring the appointment with the given id if any
  def overlappingTherapists(
      therapistIds: List[String],
      start: Long,
      end: Long,
      ignoring: Option[UUID]
  ): Set[String] =
    overlapping(start, end, ignoring).flatMap(_.therapistIds).toSet &
      therapistIds.toSet

  // Return Patients with overlapping appointments, ignoring the appintment with the given id if any
  def overlappingPatients(
      patientIds: List[UUID],
      start: Long,
      end: Long,
      ignoring: Option[UUID]
  ): Set[UUID] =
    overlapping(start, end, ignoring).flatMap(_.patientIds).toSet &
      patientIds.toSet

  // Put the full appointment under its id, replacing what was there
  private def withSlot(
      id: UUID,
      therapistIds: List[String],
      patientIds: List[UUID],
      apptType: AppointmentType,
      start: Long,
      end: Long,
      prestations: List[PrestationRow]
  ): AppointmentsState =
    copy(appointments =
      appointments.updated(
        id,
        AppointmentSlot(
          therapistIds.toSet,
          patientIds.toSet,
          apptType,
          start,
          end,
          prestations
        )
      )
    )

  // Update the state when an appointment is created
  def afterCreated(event: AppointmentCreated): AppointmentsState =
    withSlot(
      event.id,
      event.therapistIds,
      event.patientIds,
      event.apptType,
      event.startTime,
      event.endTime,
      prestations = Nil
    )

  // The event holds only what changed, so it applies to the appointment as the
  // history read knows it. A stream that never had the appointment ignores it:
  // the people added by this update learn it from their own event.
  def afterUpdated(event: AppointmentUpdated): AppointmentsState =
    copy(appointments =
      appointments.updatedWith(event.id)(
        _.map(slot =>
          slot.copy(
            therapistIds =
              slot.therapistIds -- event.therapistsRemoved ++ event.therapistsAdded,
            patientIds =
              slot.patientIds -- event.patientsRemoved ++ event.patientsAdded,
            apptType = event.apptType.getOrElse(slot.apptType),
            start = event.startTime.getOrElse(slot.start),
            end = event.endTime.getOrElse(slot.end)
          )
        )
      )
    )

  // Remove the appointment from the state when it is deleted
  def afterDeleted(event: AppointmentDeleted): AppointmentsState =
    copy(appointments = appointments - event.id)

  // The prestations of an appointment, as `AppointmentEvolve` folds them: a new
  // one at the end, at its first status
  def afterPrestationCreated(event: PrestationCreated): AppointmentsState =
    withPrestations(event.id)(
      _ :+ PrestationRow(
        prestationId = event.prestationId,
        label = event.label,
        unitPrice = event.unitPrice,
        quantity = event.quantity,
        status = PrestationStatus.TO_BILL
      )
    )

  def afterPrestationStatusUpdated(
      event: PrestationStatusUpdated
  ): AppointmentsState =
    withPrestations(event.id)(
      _.map(prestation =>
        if prestation.prestationId == event.prestationId then
          prestation.copy(status = event.status)
        else prestation
      )
    )

  def afterPrestationDeleted(event: PrestationDeleted): AppointmentsState =
    withPrestations(event.id)(
      _.filterNot(_.prestationId == event.prestationId)
    )

  // A prestation event changes an appointment the history read knows; one it
  // does not know is ignored, as `afterUpdated` does
  private def withPrestations(appointmentId: UUID)(
      change: List[PrestationRow] => List[PrestationRow]
  ): AppointmentsState =
    copy(appointments =
      appointments.updatedWith(appointmentId)(
        _.map(slot => slot.copy(prestations = change(slot.prestations)))
      )
    )

  // Update the state when a therapist is added to an appointment
  def afterTherapistAdded(
      event: TherapistAddedToAppointment
  ): AppointmentsState =
    withAppointment(event.appointment)

  // Update the state when a patient is added to an appointment
  def afterPatientAdded(
      event: PatientAddedToAppointment
  ): AppointmentsState =
    withAppointment(event.appointment)

  // The whole appointment an added-to event carries, with its prestations as
  // they were then
  private def withAppointment(
      appointment: AppointmentState
  ): AppointmentsState =
    withSlot(
      appointment.appointmentId,
      appointment.therapistIds,
      appointment.patientIds,
      appointment.apptType,
      appointment.startTime,
      appointment.endTime,
      appointment.prestations
    )
