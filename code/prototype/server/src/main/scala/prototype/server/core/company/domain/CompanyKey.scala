package prototype.server.core.company.domain

import java.util.UUID

import prototype.server.subscription.Key

/** The keys of a company's events */
object CompanyKey:

  /** The scope of the tag */
  val scope: String = "company"

  /** The key of a company, by its UUID */
  def from(value: UUID): Key = Key(scope, value.toString)
