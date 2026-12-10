package prototype.server.core.therapist.domain

import prototype.server.subscription.Key

/** The keys of a therapist's events */
object TherapistKey:

  /** The scope of the tag */
  val scope: String = "therapist"

  /** The key of a therapist, by its trigram */
  def from(value: String): Key = Key(scope, value)
