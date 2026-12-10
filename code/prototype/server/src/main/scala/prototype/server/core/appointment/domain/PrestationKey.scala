package prototype.server.core.appointment.domain

import java.util.UUID

import prototype.server.subscription.Key

/** The keys of a prestation's events */
object PrestationKey:

  /** The scope of the tag */
  val scope: String = "prestation"

  /** The key of a prestation, by its UUID */
  def from(value: UUID): Key = Key(scope, value.toString)
