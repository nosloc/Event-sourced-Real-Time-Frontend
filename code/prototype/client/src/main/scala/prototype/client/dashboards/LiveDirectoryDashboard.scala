package prototype.client.dashboards

import java.time.Instant
import java.util.UUID

import prototype.api.*
import prototype.client.Api
import prototype.client.live.{LiveData, LiveFeed, RefreshedLiveData, TraceStep}
import prototype.shared.Cursors
import prototype.shared.dashboards.{
  DirectoryDashboard,
  DirectoryDashboardEvents
}
import prototype.shared.livedata.LiveDefinition

import com.raquo.laminar.api.L.*

/** The directory dashboard of one company, either reloaded from the server or
  * computed in the browser.
  */
object LiveDirectoryDashboard:

  /** Its name in the trace, read by the step-by-step mode too. */
  val name: String = "directory dashboard"

  // The live data it asks the stream for
  val liveDef: LiveDefinition = LiveDefinition.DirectoryDashboard

  // The name of the browser's figures compared with the server's
  private val CheckName: String = s"$name, browser vs server"

  def apply(
      feed: LiveFeed,
      companyIdS: Signal[UUID]
  ): LiveData[DirectoryFigures] =
    new RefreshedLiveData[UUID, DirectoryFigures](
      feed = feed,
      key = companyIdS,
      load = (companyId, after) =>
        Api.dashboards
          .getDirectoryDashboard(
            CompanyId(companyId),
            after.map(cursor => CursorText(Cursors.encode(cursor)))
          )
          .map(response => (response.dashboard, response.cursor)),
      triggerRefresh = message =>
        DirectoryDashboardEvents.types.contains(message.eventType),
      name = name
    )

  /** Computed in the browser from the company's live therapists and
    * appointments, with the shared `DirectoryDashboard`: no request when an
    * event arrives. Its status also compares it with the server's figures, once
    * things settle.
    */
  def replayed(
      feed: LiveFeed,
      companyIdS: Signal[UUID],
      sources: DashboardSources
  ): LiveData[DirectoryFigures] =
    sources
      .withCurrentValueOf(feed.lastReceivedPositionS)
      .map { case ((therapists, appointments), position) =>
        feed.tracer.timed[DirectoryFigures](
          figures => TraceStep.Kind.FiguresComputed(name, figures),
          Option.when(position >= 0)(position)
        )(
          DirectoryDashboard(
            therapists,
            appointments,
            Instant.now()
          )
        )
      }
      .checkedAgainst(
        feed,
        CheckName,
        companyIdS,
        companyId =>
          Api.dashboards
            .getDirectoryDashboard(CompanyId(companyId))
            .map(_.dashboard)
      )
end LiveDirectoryDashboard
