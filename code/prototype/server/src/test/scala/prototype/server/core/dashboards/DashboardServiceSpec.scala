package prototype.server.core.dashboards

import cats.effect.*
import cats.effect.testing.scalatest.AsyncIOSpec
import cats.syntax.all.*

import prototype.api.*
import prototype.server.core.appointment.InMemoryAppointmentService
import prototype.server.core.company.InMemoryCompanyService
import prototype.server.core.dashboards.DashboardFixtures.{date, patient, timestamp}
import prototype.server.core.therapist.InMemoryTherapistService
import prototype.server.sync.{Coverage, ReadModel}

import org.scalatest.flatspec.AsyncFlatSpec
import org.scalatest.matchers.should.Matchers

/** The dashboards as a client of the service sees them, on in-memory company,
  * therapist and appointment services (no database). What matters here is how
  * the data is gathered (which therapists and appointments belong to the
  * company), not the counting, which has its own specs.
  */
class DashboardServiceSpec
    extends AsyncFlatSpec
    with AsyncIOSpec
    with Matchers:

  private val address = Address("Rue du Lac", "12", "Lausanne", "VD")

  private final class World(
      val companies: CompanyService[IO],
      val therapists: InMemoryTherapistService,
      val appointments: InMemoryAppointmentService,
      val dashboards: DashboardServiceImpl
  )

  // A fresh set of services per test
  private val newWorld: IO[World] =
    for
      companies <- InMemoryCompanyService()
      therapists <- InMemoryTherapistService(companies)
      appointments <- InMemoryAppointmentService(therapists)
      dashboards <- DashboardServiceImpl(
        companies,
        therapists,
        appointments,
        _ => IO.pure(Coverage.Verdict.Covered)
      )
    yield World(companies, therapists, appointments, dashboards)

  private def addCompany(w: World, name: String): IO[CompanyId] =
    w.companies.createCompany(name, address).map(_.companyId)

  private def addTherapist(w: World, trigram: String, company: CompanyId): IO[TherapistId] =
    w.therapists
      .createTherapist("First", "Last", TherapistId(trigram), company, Role.PSYCHOLOGIST)
      .map(_.therapist.therapistId)

  private def addAppointment(
      w: World,
      therapists: List[TherapistId],
      patients: List[PatientId],
      day: String,
      hour: Int
  ): IO[Appointment] =
    w.appointments
      .createAppointment(
        therapists,
        patients,
        AppointmentType.INDIVIDUAL,
        TimeRange(timestamp(day, hour), timestamp(day, hour + 1))
      )
      .map(_.appointment)

  "Every dashboard" should "fail with CompanyNotFound for an unknown company" in {
    val unknown = CompanyId(java.util.UUID.fromString("00000000-0000-4000-8000-000000000000"))

    for
      w <- newWorld
      directory <- w.dashboards.getDirectoryDashboard(unknown).attempt
      activity <- w.dashboards
        .getActivityDashboard(unknown, PeriodUnit.WEEK, date("2026-10-12"))
        .attempt
      billing <- w.dashboards.getBillingDashboard(unknown).attempt
    yield
      directory shouldBe Left(CompanyNotFound())
      activity shouldBe Left(CompanyNotFound())
      billing shouldBe Left(CompanyNotFound())
  }

  it should "report the older of its two reads' cursors, commit group first" in {
    // By position alone the therapists' read (5) would look older; in delivery
    // order the appointments' read (commit group 1) is
    val therapistsCursor = Cursor(commitGroup = 2L, position = 5L)
    val appointmentsCursor = Cursor(commitGroup = 1L, position = 9L)
    for
      companies <- InMemoryCompanyService()
      therapists <- InMemoryTherapistService(companies, therapistsCursor)
      appointments <- InMemoryAppointmentService(therapists, appointmentsCursor)
      dashboards <- DashboardServiceImpl(
        companies,
        therapists,
        appointments,
        _ => IO.pure(Coverage.Verdict.Covered)
      )
      company <- companies.createCompany("Mine", address).map(_.companyId)
      directory <- dashboards.getDirectoryDashboard(company)
      activity <- dashboards.getActivityDashboard(
        company,
        PeriodUnit.WEEK,
        date("2026-10-12")
      )
      billing <- dashboards.getBillingDashboard(company)
    yield
      directory.cursor shouldBe appointmentsCursor
      activity.cursor shouldBe appointmentsCursor
      billing.cursor shouldBe appointmentsCursor
  }

  // For the cases that must not check the coverage: no `after`, or one that
  // cannot be read
  private val neverChecked: Cursor => IO[Coverage.Verdict] =
    _ => IO.raiseError(AssertionError("The coverage must not be checked"))

  private val unknown =
    CompanyId(java.util.UUID.fromString("00000000-0000-4000-8000-000000000000"))

  // Dashboards on empty services, with this coverage and these read cursors
  private def gated(
      coverage: Cursor => IO[Coverage.Verdict],
      therapistsCursor: Cursor = Cursor(0L, 1L),
      appointmentsCursor: Cursor = Cursor(0L, 1L)
  ): IO[(CompanyService[IO], DashboardServiceImpl)] =
    for
      companies <- InMemoryCompanyService()
      therapists <- InMemoryTherapistService(companies, therapistsCursor)
      appointments <- InMemoryAppointmentService(therapists, appointmentsCursor)
      dashboards <- DashboardServiceImpl(companies, therapists, appointments, coverage)
    yield (companies, dashboards)

  // The three dashboards of `company`, asked with `after`
  private def allThree(
      dashboards: DashboardServiceImpl,
      company: CompanyId,
      after: Option[CursorText]
  ): IO[List[Either[Throwable, Cursor]]] =
    List(
      dashboards.getDirectoryDashboard(company, after).map(_.cursor),
      dashboards
        .getActivityDashboard(company, PeriodUnit.WEEK, date("2026-10-12"), after)
        .map(_.cursor),
      dashboards.getBillingDashboard(company, after).map(_.cursor)
    ).traverse(_.attempt)

  "The gate" should "answer NotYetCovered before reading anything while the store has not delivered up to after" in {
    // An unknown company: a read would fail with CompanyNotFound instead
    for
      (_, dashboards) <- gated(_ => IO.pure(Coverage.Verdict.NotDelivered))
      results <- allThree(dashboards, unknown, Some(CursorText("0.9")))
    yield results shouldBe List.fill(3)(Left(NotYetCovered()))
  }

  it should "answer NotYetCovered before reading anything while a read model is behind" in {
    val behind = ReadModel("appointments", Set.empty, Set.empty)
    for
      (_, dashboards) <- gated(_ => IO.pure(Coverage.Verdict.Behind(List(behind))))
      results <- allThree(dashboards, unknown, Some(CursorText("0.9")))
    yield results shouldBe List.fill(3)(Left(NotYetCovered()))
  }

  it should "answer InvalidCursor for an after it cannot read, without checking the coverage" in {
    for
      (_, dashboards) <- gated(neverChecked)
      results <- allThree(dashboards, unknown, Some(CursorText("abc")))
    yield results shouldBe List.fill(3)(Left(InvalidCursor()))
  }

  it should "not check the coverage without after" in {
    for
      (companies, dashboards) <- gated(neverChecked)
      company <- companies.createCompany("Mine", address).map(_.companyId)
      results <- allThree(dashboards, company, None)
    yield results shouldBe List.fill(3)(Right(Cursor(0L, 1L)))
  }

  it should "check the coverage of the after it read, and answer it when it is above the oldest read" in {
    for
      asked <- Ref.of[IO, List[Cursor]](Nil)
      (companies, dashboards) <- gated(
        cursor => asked.update(_ :+ cursor).as(Coverage.Verdict.Covered),
        therapistsCursor = Cursor(0L, 5L),
        appointmentsCursor = Cursor(0L, 9L)
      )
      company <- companies.createCompany("Mine", address).map(_.companyId)
      results <- allThree(dashboards, company, Some(CursorText("0.7")))
      checked <- asked.get
    yield
      checked shouldBe List.fill(3)(Cursor(0L, 7L))
      results shouldBe List.fill(3)(Right(Cursor(0L, 7L)))
  }

  it should "answer the oldest read when it is above the covered after" in {
    for
      (companies, dashboards) <- gated(
        _ => IO.pure(Coverage.Verdict.Covered),
        therapistsCursor = Cursor(0L, 5L),
        appointmentsCursor = Cursor(0L, 9L)
      )
      company <- companies.createCompany("Mine", address).map(_.companyId)
      results <- allThree(dashboards, company, Some(CursorText("0.3")))
    yield results shouldBe List.fill(3)(Right(Cursor(0L, 5L)))
  }

  "The directory" should "count only the therapists and appointments of the company" in {
    for
      w <- newWorld
      mine <- addCompany(w, "Mine")
      other <- addCompany(w, "Other")
      arb <- addTherapist(w, "arb", mine)
      mdp <- addTherapist(w, "mdp", mine)
      out <- addTherapist(w, "out", other)
      ann = patient(1)
      bob = patient(2)
      _ <- addAppointment(w, List(arb), List(ann), "2026-10-12", 9)
      _ <- addAppointment(w, List(mdp), List(bob), "2026-10-12", 9)
      _ <- addAppointment(w, List(out), List(bob), "2026-10-13", 9)
      result <- w.dashboards.getDirectoryDashboard(mine).map(_.dashboard)
    yield
      result.therapists shouldBe 2
      result.appointments shouldBe 2
      result.patientsSeen shouldBe 2
  }

  it should "count an appointment once when two therapists of the company are in it" in {
    for
      w <- newWorld
      mine <- addCompany(w, "Mine")
      arb <- addTherapist(w, "arb", mine)
      mdp <- addTherapist(w, "mdp", mine)
      ann = patient(1)
      _ <- addAppointment(w, List(arb, mdp), List(ann), "2026-10-12", 9)
      result <- w.dashboards.getDirectoryDashboard(mine).map(_.dashboard)
    yield
      result.appointments shouldBe 1
      result.patientsPerTherapist.map(_.count) shouldBe List(1, 1)
  }

  it should "count an appointment for each company that has one of its therapists" in {
    for
      w <- newWorld
      a <- addCompany(w, "A")
      b <- addCompany(w, "B")
      arb <- addTherapist(w, "arb", a)
      mdp <- addTherapist(w, "mdp", b)
      ann = patient(1)
      _ <- addAppointment(w, List(arb, mdp), List(ann), "2026-10-12", 9)
      forA <- w.dashboards.getDirectoryDashboard(a).map(_.dashboard)
      forB <- w.dashboards.getDirectoryDashboard(b).map(_.dashboard)
    yield
      forA.appointments shouldBe 1
      forB.appointments shouldBe 1
  }

  "The activity dashboard" should "count the company's appointments of the chosen week" in {
    for
      w <- newWorld
      mine <- addCompany(w, "Mine")
      arb <- addTherapist(w, "arb", mine)
      ann = patient(1)
      _ <- addAppointment(w, List(arb), List(ann), "2026-10-13", 9)
      _ <- addAppointment(w, List(arb), List(ann), "2026-10-14", 9)
      _ <- addAppointment(w, List(arb), List(ann), "2026-10-21", 9)
      result <- w.dashboards
        .getActivityDashboard(mine, PeriodUnit.WEEK, date("2026-10-14"))
        .map(_.dashboard)
    yield
      result.appointments shouldBe 2
      result.patientsSeen shouldBe 1
      result.busiestTherapist shouldBe Some(TherapistCount(arb, 2))
  }

  "The billing dashboard" should "sum the prestations of the company by status" in {
    for
      w <- newWorld
      mine <- addCompany(w, "Mine")
      other <- addCompany(w, "Other")
      arb <- addTherapist(w, "arb", mine)
      mdp <- addTherapist(w, "mdp", mine)
      out <- addTherapist(w, "out", other)
      ann = patient(1)
      shared <- addAppointment(w, List(arb, mdp), List(ann), "2026-10-12", 9)
      foreign <- addAppointment(w, List(out), List(ann), "2026-10-12", 11)
      _ <- w.appointments.createPrestation(shared.appointmentId, "Consultation", 2, 50f)
      withPrestation <- w.appointments.createPrestation(shared.appointmentId, "Report", 1, 30f)
      _ <- w.appointments.createPrestation(foreign.appointmentId, "Consultation", 1, 999f)
      reportId = withPrestation.appointment.prestations.find(_.label == "Report").get.prestationId
      _ <- w.appointments.updatePrestationStatus(shared.appointmentId, reportId, PrestationStatus.BILLED)
      result <- w.dashboards.getBillingDashboard(mine).map(_.dashboard)
    yield
      // The appointment with two therapists of the company is counted once,
      // and the other company's prestation is left out
      result.amountPerStatus shouldBe
        AmountPerStatus(toBill = 100f, billed = 30f, paid = 0f, cancelled = 0f)
      result.oldestToBill.map(_.appointmentId) shouldBe List(shared.appointmentId)
  }
