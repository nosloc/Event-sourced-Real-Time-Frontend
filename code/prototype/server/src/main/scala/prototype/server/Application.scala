package prototype.server

import scala.concurrent.duration.*

import cats.effect.*

import fs2.concurrent.Topic

import prototype.api.*
import prototype.server.auth.*
import prototype.server.config.AppConfig
import prototype.server.config.syntax.loadIO
import prototype.server.core.PrototypeEventCodec
import prototype.server.core.appointment.api.AppointmentServiceImpl
import prototype.server.core.appointment.persistence.{
  AppointmentProjection,
  AppointmentRepository
}
import prototype.server.core.company.api.CompanyServiceImpl
import prototype.server.core.company.persistence.{
  CompanyProjection,
  CompanyRepository
}
import prototype.server.core.dashboards.*
import prototype.server.core.patient.api.PatientServiceImpl
import prototype.server.core.patient.persistence.{
  PatientProjection,
  PatientRepository
}
import prototype.server.core.therapist.api.TherapistServiceImpl
import prototype.server.core.therapist.persistence.{
  TherapistProjection,
  TherapistRepository
}
import prototype.server.demo.{DemoDataGenerator, DemoDataServiceImpl}
import prototype.server.eventfeed.{
  EventFeed,
  EventFeedProjection,
  EventFeedRoutes,
  EventStoreServiceImpl
}
import prototype.server.faults.{
  FaultInjection,
  FaultInjectionServiceImpl,
  SlowSnapshots
}
import prototype.server.sync.{Coverage, NewestLoad}
import prototype.shared.{Greeting, StreamHeartbeat}
import prototype.shared.events.PrototypeEvent

import persistent4s.EventEnvelope
import persistent4s.monitoring.MonitoringServer
import persistent4s.postgres.PostgresModule

import com.comcast.ip4s.*
import org.http4s.*
import org.http4s.dsl.io.*
import org.http4s.ember.server.EmberServerBuilder
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.slf4j.Slf4jLogger
import org.typelevel.otel4s.metrics.{Meter, MeterProvider}
import org.typelevel.otel4s.trace.{Tracer, TracerProvider}
import pureconfig.ConfigSource

given Tracer[IO] = Tracer.Implicits.noop
given Meter[IO] = Meter.Implicits.noop
private given TracerProvider[IO] = TracerProvider.noop[IO]
private given MeterProvider[IO] = MeterProvider.noop[IO]

object App extends IOApp.Simple:

  private given Logger[IO] = Slf4jLogger.getLogger[IO]

  private val greetingRoute = HttpRoutes
    .of[IO] { case GET -> Root / "api" / "hello" =>
      Ok(Greeting.greet("World !"))
    }

  final case class Services(
      companies: CompanyService[IO],
      therapists: TherapistService[IO],
      patients: PatientService[IO],
      appointments: AppointmentService[IO],
      eventStore: EventStoreService[IO],
      eventFeed: EventFeed,
      faults: FaultInjection,
      routes: HttpRoutes[IO]
  )

  private val program =
    for
      config <- ConfigSource.default.loadIO[AppConfig]
      services <- makeWithConfig(config, withSeed = true, withMonitoring = true)
      server <- EmberServerBuilder
        .default[IO]
        .withHost(config.ember.host)
        .withPort(config.ember.port)
        .withHttpApp(ErrorLogging(services.routes.orNotFound))
        // The live event streams never end on their own: without this, a
        // stop waits 30 s for them before releasing the port
        .withShutdownTimeout(1.second)
        .build
    yield server

  /** @param heartbeatPeriod
    *   the time between two heartbeats on the event streams (shorter in tests)
    */
  def makeWithConfig(
      config: AppConfig,
      withSeed: Boolean = false,
      withMonitoring: Boolean = false,
      heartbeatPeriod: FiniteDuration = StreamHeartbeat.Period
  ): Resource[IO, Services] =
    for
      // Persistent4s
      database <- PostgresModule.makeWithConfig[IO](
        config.postgres
      )
      events <- database.domain(PrototypeEventCodec.eventCodec)
      // Always created, with no fault. Off, it adds nothing anywhere and
      // `/api/faults` is not mounted (`Routes.all` below)
      faults <- FaultInjection.make(config.faults.enabled).toResource
      _ <- (
        if faults.enabled then
          Logger[IO].warn(
            "Fault injection is on: the faults can be set on /api/faults"
          )
        else Logger[IO].info("Fault injection is off")
      ).toResource
      // Its port is fixed: off in the tests, so they can run while a dev
      // server is up
      _ <-
        if withMonitoring then
          MonitoringServer
            .make(database.checkpoint, database.sendNotification, port"9595")
        else Resource.unit[IO]
      // Loads the lists with the events their read model has not saved yet
      newestLoad = NewestLoad(events.eventStore, PrototypeEventCodec.eventCodec)
      companies = CompanyRepository.make(database.sessions)
      companyService = CompanyServiceImpl(companies, newestLoad)(using
        events.commandRuntime
      )
      patients = PatientRepository.make(database.sessions)
      patientServiceImpl = PatientServiceImpl(patients, newestLoad)(using
        events.commandRuntime
      )
      therapists = TherapistRepository.make(database.sessions)
      therapistServiceImpl = TherapistServiceImpl(therapists, newestLoad)(using
        events.commandRuntime
      )
      appointments = AppointmentRepository.make(database.sessions)
      // The appointment commands wait for their projection: it publishes on
      // this topic after each commit (SyncCommandHandler)
      appointmentUpdates <- AppointmentProjection.updates.toResource
      appointmentServiceImpl = AppointmentServiceImpl(
        appointments,
        appointmentUpdates,
        therapistServiceImpl,
        companyService,
        newestLoad
      )(using events.commandRuntime)
      // Every stored event, published once for the open event streams
      publishedEvents <- Topic[IO, EventEnvelope[PrototypeEvent]].toResource
      _ <- events.leaderElectedProjectionRuntime.startAll { registered =>
        registered.run(
          CompanyProjection(
            companies,
            faults.readModelWait(ReadModel.COMPANIES)
          )
        )
        registered.run(
          TherapistProjection(
            therapists,
            faults.readModelWait(ReadModel.THERAPISTS)
          )
        )
        registered.run(
          PatientProjection(patients, faults.readModelWait(ReadModel.PATIENTS))
        )
        registered.run(
          AppointmentProjection(
            appointments,
            faults.readModelWait(ReadModel.APPOINTMENTS)
          ),
          Some(appointmentUpdates)
        )
        registered.run(EventFeedProjection(publishedEvents, faults.feedWait))
      }
      // A dashboard asked with `after` is computed only once the store has
      // delivered up to it and both read models cover it; before, it answers
      // `NotYetCovered`
      coverage = Coverage(events.eventStore, database.checkpoint)
      dashboardServiceImpl <- DashboardServiceImpl(
        companyService,
        therapistServiceImpl,
        appointmentServiceImpl,
        coverage.check(
          List(therapistServiceImpl.readModel, appointmentServiceImpl.readModel)
        )
      ).toResource
      // Only the dev account is created at boot; the demo data is generated on
      // request
      _ <-
        if withSeed then
          DevAccount
            .ensure(therapistServiceImpl)(using events.commandRuntime)
            .toResource
        else Resource.unit[IO]
      // Generates the demo data on request, through the command handlers;
      // the repositories are only read, to wait for the projections
      demoDataServiceImpl <- DemoDataServiceImpl
        .make(
          DemoDataGenerator(companies, therapists, patients, appointments)(using
            events.commandRuntime
          ),
          therapistServiceImpl
        )
        .toResource
      // Reads the stored events themselves, not a read model
      eventStoreServiceImpl = EventStoreServiceImpl(
        events.eventStore,
        PrototypeEventCodec.eventCodec
      )
      eventFeed <- EventFeed.make(
        PrototypeEventCodec.eventCodec,
        publishedEvents,
        events.eventStore,
        heartbeatPeriod
      )
      tokens <- Resource.eval(Ref.of[IO, Map[Token, TherapistId]](Map.empty))
      authServiceImpl = new AuthServiceImpl(tokens, therapistServiceImpl)
      authChecker = AuthChecker(tokens)
      middleware = new AuthMiddleware(authChecker)
      routes <- Routes.all(
        greetingRoute,
        middleware,
        companyService,
        therapistServiceImpl,
        appointmentServiceImpl,
        patientServiceImpl,
        dashboardServiceImpl,
        demoDataServiceImpl,
        eventStoreServiceImpl,
        Option.when(faults.enabled)(FaultInjectionServiceImpl(faults)),
        EventFeedRoutes(eventFeed, faults.streamWait),
        authServiceImpl
      )
    yield Services(
      companyService,
      therapistServiceImpl,
      patientServiceImpl,
      appointmentServiceImpl,
      eventStoreServiceImpl,
      eventFeed,
      faults,
      SlowSnapshots(faults)(routes)
    )

  def run: IO[Unit] = program.useForever
