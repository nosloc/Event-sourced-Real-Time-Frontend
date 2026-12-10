package prototype.server.core.patient.domain

import java.util.UUID

import prototype.server.subscription.Key

/** The keys of a patient's events */
object PatientKey:

  /** The scope of the tag */
  val scope: String = "patient"

  /** The key of a patient, by its UUID */
  def from(value: UUID): Key = Key(scope, value.toString)
