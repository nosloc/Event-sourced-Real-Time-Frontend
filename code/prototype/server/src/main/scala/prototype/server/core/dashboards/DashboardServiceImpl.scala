package prototype.server.core.dashboards

import cats.effect.*
import cats.syntax.all.*

import prototype.api.*
import prototype.server.sync.Coverage
import prototype.shared.Cursors
import prototype.shared.dashboards.*

import org.typelevel.log4cats.slf4j.Slf4jLogger
import smithy4s.time.LocalDate

trait DashboardServiceImpl extends DashboardService[IO]

object DashboardServiceImpl:

  private val logger = Slf4jLogger.getLogger[IO]

  /** The dashboards, computed from the company, therapist and appointment
    * services.
    *
    * @param coverage
    *   whether every event up to a cursor is in the figures (`Coverage.check`,
    *   on the read models the dashboards are computed from): a request with
    *   `after` is answered only once it is `Covered`
    */
  def apply(
      companyService: CompanyService[IO],
      therapistService: TherapistService[IO],
      appointmentService: AppointmentService[IO],
      coverage: Cursor => IO[Coverage.Verdict]
  ): IO[DashboardServiceImpl] =
    IO.pure(new DashboardServiceImpl {

      override def getBillingDashboard(
          companyId: CompanyId,
          after: Option[CursorText]
      ): IO[GetBillingDashboardOutput] =
        for
          covered <- requireCovered(after)
          (_, therapistsCursor) <- getCompanyTherapists(companyId)
          (companyAppointments, appointmentsCursor) <-
            getCompanyAppointments(companyId)
          now <- IO.realTimeInstant
          figures = BillingDashboard(
            companyAppointments,
            now
          )
        yield GetBillingDashboardOutput(
          figures,
          answerCursor(covered, oldest(therapistsCursor, appointmentsCursor))
        )

      override def getDirectoryDashboard(
          companyId: CompanyId,
          after: Option[CursorText]
      ): IO[GetDirectoryDashboardOutput] =
        for
          covered <- requireCovered(after)
          (therapists, therapistsCursor) <- getCompanyTherapists(companyId)
          (companyAppointments, appointmentsCursor) <-
            getCompanyAppointments(companyId)
          now <- IO.realTimeInstant
          figures = DirectoryDashboard(
            therapists,
            companyAppointments,
            now
          )
        yield GetDirectoryDashboardOutput(
          figures,
          answerCursor(covered, oldest(therapistsCursor, appointmentsCursor))
        )

      override def getActivityDashboard(
          companyId: CompanyId,
          unit: PeriodUnit,
          date: LocalDate,
          after: Option[CursorText]
      ): IO[GetActivityDashboardOutput] =
        for
          covered <- requireCovered(after)
          (therapists, therapistsCursor) <- getCompanyTherapists(companyId)
          (companyAppointments, appointmentsCursor) <-
            getCompanyAppointments(companyId)
          figures = ActivityDashboard(
            therapists,
            companyAppointments,
            unit,
            date
          )
        yield GetActivityDashboardOutput(
          figures,
          answerCursor(covered, oldest(therapistsCursor, appointmentsCursor))
        )

      /** Checks `after` before anything is read or computed.
        *
        * @param after
        *   the request's `after`, if any
        * @return
        *   the cursor read from `after`, or None without one. Fails with
        *   `InvalidCursor` when `after` cannot be read, and with
        *   `NotYetCovered` while it is not covered
        */
      private def requireCovered(
          after: Option[CursorText]
      ): IO[Option[Cursor]] =
        after.traverse { text =>
          for
            cursor <- IO.fromOption(Cursors.decode(text.value))(
              InvalidCursor()
            )
            verdict <- coverage(cursor)
            _ <- verdict match
              case Coverage.Verdict.Covered      => IO.unit
              case Coverage.Verdict.NotDelivered =>
                logger.info(s"Not yet delivered up to ${text.value}") *>
                  IO.raiseError(NotYetCovered())
              case Coverage.Verdict.Behind(readModels) =>
                logger.info(
                  s"Not yet covered up to ${text.value}: " +
                    readModels.map(_.name).mkString(", ")
                ) *> IO.raiseError(NotYetCovered())
          yield cursor
        }

      /** The answer's cursor: every event up to it is in the figures.
        *
        * @param covered
        *   the `after` checked to be covered, if any. Covered means delivered,
        *   so every later event lands above it
        * @param read
        *   the oldest checkpoint of the reads the figures come from
        * @return
        *   the higher of the two
        */
      private def answerCursor(covered: Option[Cursor], read: Cursor): Cursor =
        covered.fold(read)(Cursors.ordering.max(_, read))

      // Each read has its own cursor, we only keep the oldest of the two
      private def oldest(
          therapistsCursor: Cursor,
          appointmentsCursor: Cursor
      ): Cursor =
        Cursors.ordering.min(therapistsCursor, appointmentsCursor)

      // The therapists of the company, with the cursor of the read
      private def getCompanyTherapists(
          companyId: CompanyId
      ): IO[(List[Therapist], Cursor)] =
        companyService.getCompany(companyId) *>
          therapistService.listTherapists().map { output =>
            (
              output.therapists.filter(_.companyId == companyId),
              output.cursor
            )
          }
      end getCompanyTherapists

      // The appointments of the company, with the cursor of the read
      private def getCompanyAppointments(
          companyId: CompanyId
      ): IO[(List[Appointment], Cursor)] =
        appointmentService
          .listCompanyAppointments(companyId)
          .map(output => (output.appointments, output.cursor))

    })
