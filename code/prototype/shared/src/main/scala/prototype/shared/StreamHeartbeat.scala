package prototype.shared

import scala.concurrent.duration.*

/** The heartbeat of each event stream: a named event (like `StreamOpened`)
  * whose data is a `Heartbeat`, sent every `Period` even when no event comes. A
  * link that misses `MissedPeriods` heartbeats in a row is considered broken.
  */
object StreamHeartbeat:
  val EventType = "Heartbeat"

  val Period: FiniteDuration = 5.seconds

  val MissedPeriods: Int = 3
