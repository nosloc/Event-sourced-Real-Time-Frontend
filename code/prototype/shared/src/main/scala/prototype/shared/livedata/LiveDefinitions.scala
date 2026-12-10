package prototype.shared.livedata

/** The live data a client can subscribe to. */
enum LiveDefinition:

  /** Every company */
  case Companies

  /** Every therapist */
  case Therapists

  /** Every patient */
  case Patients

  /** Every event */
  case Everything

  /** The appointments of one therapist */
  case TherapistAppointments(therapistId: String)

  /** The appointments of one company */
  case CompanyAppointments(companyId: String)

  /** The events the billing dashboard reacts to */
  case BillingDashboard

  /** The events the activity dashboard reacts to */
  case ActivityDashboard

  /** The events the directory dashboard reacts to */
  case DirectoryDashboard

  /** Its name and optional value, as a query parameter */
  def toPair: (String, Option[String]) =
    this match
      case Companies                 => ("companies", None)
      case Therapists                => ("therapists", None)
      case Patients                  => ("patients", None)
      case Everything                => ("everything", None)
      case TherapistAppointments(id) =>
        (LiveDefinition.TherapistAppointmentsName, Some(id))
      case CompanyAppointments(id) =>
        (LiveDefinition.CompanyAppointmentsName, Some(id))
      case BillingDashboard   => ("billingDashboard", None)
      case ActivityDashboard  => ("activityDashboard", None)
      case DirectoryDashboard => ("directoryDashboard", None)
    end match
  end toPair

object LiveDefinition:

  // Reads a definition from a parameter's value, or gives an error
  private type Reader = Option[String] => Either[String, LiveDefinition]

  // A definition without a value
  private def EmptyReader(name: String, liveDef: LiveDefinition): Reader =
    case None                 => Right(liveDef)
    case Some(s) if s.isEmpty => Right(liveDef)
    case Some(_)              => Left(s"$name takes no value")

  // A definition with one non-empty value
  private def OneParameterReader(
      name: String,
      liveDef: String => LiveDefinition
  ): Reader =
    case Some(value) if value.nonEmpty => Right(liveDef(value))
    case _                             => Left(s"$name needs a value")

  private val TherapistAppointmentsName = "therapistAppointments"
  private val CompanyAppointmentsName = "companyAppointments"

  // Each definition's reader, by name
  private val readers: Map[String, Reader] =
    val withoutParameter = List(
      Companies,
      Therapists,
      Patients,
      Everything,
      BillingDashboard,
      ActivityDashboard,
      DirectoryDashboard
    ).map { liveDef =>
      val name = liveDef.toPair._1
      name -> EmptyReader(name, liveDef)
    }
    val withParameter = List(
      TherapistAppointmentsName -> OneParameterReader(
        TherapistAppointmentsName,
        TherapistAppointments.apply
      ),
      CompanyAppointmentsName -> OneParameterReader(
        CompanyAppointmentsName,
        CompanyAppointments.apply
      )
    )
    (withoutParameter ++ withParameter).toMap
  end readers

  /** The definition of a query parameter, or an error */
  def fromPair(pair: (String, Option[String])): Either[String, LiveDefinition] =
    val (name, value) = pair
    readers.get(name) match
      case None         => Left(s"No live data named $name")
      case Some(reader) => reader(value)
  end fromPair
end LiveDefinition
