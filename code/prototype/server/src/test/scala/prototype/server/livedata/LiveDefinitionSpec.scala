package prototype.server.livedata

import prototype.shared.livedata.LiveDefinition
import prototype.shared.livedata.LiveDefinition.*

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A live definition written as a query parameter (`toPair`) and read back
  * (`fromPair`).
  */
class LiveDefinitionSpec extends AnyFlatSpec with Matchers:

  private val withoutParameter: List[LiveDefinition] = List(
    Companies,
    Therapists,
    Patients,
    Everything,
    BillingDashboard,
    ActivityDashboard,
    DirectoryDashboard
  )

  private val withParameter: List[LiveDefinition] = List(
    TherapistAppointments("ABC"),
    CompanyAppointments("3f2b6c1e-0d4a-4c5e-9b7a-2e8f1d6c4a90")
  )

  "A live definition" should "read back as itself" in {
    (withoutParameter ++ withParameter).foreach(liveDef =>
      fromPair(liveDef.toPair) shouldBe Right(liveDef)
    )
  }

  "A definition without a parameter" should "read an empty value as no value" in {
    withoutParameter.foreach { liveDef =>
      val (name, _) = liveDef.toPair
      fromPair((name, Some(""))) shouldBe Right(liveDef)
    }
  }

  it should "refuse a value" in {
    fromPair(("therapists", Some("x"))) shouldBe Left(
      "therapists takes no value"
    )
  }

  "A definition with a parameter" should "refuse a missing value" in {
    fromPair(("therapistAppointments", None)) shouldBe Left(
      "therapistAppointments needs a value"
    )
  }

  it should "refuse an empty value" in {
    fromPair(("companyAppointments", Some(""))) shouldBe Left(
      "companyAppointments needs a value"
    )
  }

  "An unknown name" should "be refused" in {
    fromPair(("foo", None)) shouldBe Left("No live data named foo")
  }
end LiveDefinitionSpec
