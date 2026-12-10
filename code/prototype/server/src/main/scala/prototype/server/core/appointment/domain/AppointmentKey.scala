package prototype.server.core.appointment.domain

import java.util.UUID

import prototype.server.subscription.Key

/** The keys of an appointment's events */
object AppointmentKey:

  /** The scope of the tag */
  val scope: String = "appointment"

  /** The key of an appointment, by its UUID */
  def from(value: UUID): Key = Key(scope, value.toString)
