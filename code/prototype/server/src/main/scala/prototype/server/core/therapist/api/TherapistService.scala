package prototype.server.core.therapist.api

import cats.effect.IO

import prototype.api.*
import prototype.server.core.therapist.commands.CreateTherapist
import prototype.server.core.therapist.domain.TherapistError.*
import prototype.server.core.therapist.persistence.{
  TherapistProjection,
  TherapistProjectionName,
  TherapistRepository
}
import prototype.server.eventfeed.ApiCursor
import prototype.server.sync.{NewestLoad, ReadModel}
import prototype.shared.events.PrototypeEvent
import prototype.shared.livedata.LiveDefinition
import prototype.shared.therapist.TherapistState

import persistent4s.CommandRuntime

import org.typelevel.log4cats.slf4j.Slf4jLogger

class TherapistServiceImpl(
    therapists: TherapistRepository,
    load: NewestLoad
)(using CommandRuntime[IO, PrototypeEvent])
    extends TherapistService[IO]:

  private val logger = Slf4jLogger.getLogger[IO]

  // A load sends exactly what the projection applies. Public: the dashboards
  // check that it covers their `after`
  val readModel: ReadModel =
    val handled = TherapistProjection(therapists).filter
    ReadModel(TherapistProjectionName, eventTypes = handled, handled = handled)

  // The role is stored as its name: a name nobody can read back means the
  // stored data is corrupted, not that the caller did something wrong
  // Sorted by id: the list is shown to users and a projection has no stable order
  override def listTherapists(): IO[ListTherapistsOutput] =
    load(readModel, LiveDefinition.Therapists)(therapists.allTherapists).map(
      loaded =>
        ListTherapistsOutput(
          loaded.snapshot.sortBy(_.therapistId).map(TherapistState.toTherapist),
          loaded.cursor,
          loaded.catchUp
        )
    )

  override def getTherapist(therapistId: TherapistId): IO[GetTherapistOutput] =
    therapists.find(therapistId.value).flatMap {
      case Some(state) =>
        IO.pure(GetTherapistOutput(TherapistState.toTherapist(state)))
      case None => IO.raiseError(TherapistNotFound(therapistId))
    }

  // The therapist id (a trigram) is chosen by the caller. The handler also
  // checks that the company exists, by reading the company's own events.
  override def createTherapist(
      firstName: String,
      lastName: String,
      therapistId: TherapistId,
      companyId: CompanyId,
      role: Role
  ): IO[CreateTherapistOutput] =
    for
      events <- CreateTherapist.Handler.runOrRaise[IO](
        CreateTherapist(
          therapistId.value,
          firstName,
          lastName,
          companyId.value,
          role
        )
      ) {
        case THERAPIST_ALREADY_EXISTS(_)    => TherapistAlreadyExists()
        case THERAPIST_COMPANY_NOT_FOUND(_) => CompanyNotFound()
        case THERAPIST_NAME_EMPTY(_)        => InvalidTherapist()
      }
      _ <- logger.info(
        s"Created therapist ${therapistId.value} for company ${companyId.value}"
      )
      cursor <- ApiCursor.required(ApiCursor.lastWritten(events))
    yield CreateTherapistOutput(
      Therapist(firstName, lastName, therapistId, companyId, role),
      cursor
    )
