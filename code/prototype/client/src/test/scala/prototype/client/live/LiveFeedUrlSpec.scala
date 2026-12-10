package prototype.client.live

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** `LiveFeed.urlOf`: the stream's URL for a list of query parameters. */
class LiveFeedUrlSpec extends AnyFlatSpec with Matchers:

  "The stream's URL" should "have no query without parameters" in {
    LiveFeed.urlOf(Nil) shouldBe "/api/events/stream"
  }

  it should "write a missing value empty" in {
    LiveFeed.urlOf(List("therapists" -> None)) shouldBe
      "/api/events/stream?therapists="
  }

  it should "keep the parameters in order" in {
    LiveFeed.urlOf(
      List(
        "companies" -> None,
        "therapistAppointments" -> Some("ABC"),
        "billingDashboard" -> None
      )
    ) shouldBe
      "/api/events/stream?companies=&therapistAppointments=ABC&billingDashboard="
  }

  it should "encode a value" in {
    LiveFeed.urlOf(List("therapistAppointments" -> Some("A&B C"))) shouldBe
      "/api/events/stream?therapistAppointments=A%26B+C"
  }
end LiveFeedUrlSpec
