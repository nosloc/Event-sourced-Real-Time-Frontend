package prototype.client

import prototype.api.*

import org.scalajs.dom

/** An error found by the client itself before anything is sent (for example a
  * quantity that is not a number); its text is shown as it is.
  */
final case class InvalidInput(message: String) extends Exception(message)

object ErrorMessages:
  def errorToMessage(error: Throwable): String =
    error match
      case TherapistBusy(ids) =>
        s"Already booked at that time: ${ids.map(_.value).mkString(", ")}."
      case PatientBusy(_) =>
        "A patient already has an appointment at that time."
      case InvalidParticipants() =>
        "An appointment needs at least one therapist."
      case InvalidTimeRange()      => "The appointment time range is invalid."
      case AppointmentNotFound()   => "The appointment was not found."
      case TherapistsNotFound(ids) =>
        s"Therapist not found: ${ids.map(_.value).mkString(",")}."
      case PatientsNotFound(ids) =>
        s"Patient not found: ${ids.map(_.value).mkString(",")}."
      case InvalidPrestation() =>
        "A prestation needs a label, a quantity of at least 1 and a price of 0 or more."
      case InvalidStatusChange()  => "This status change is not allowed."
      case PrestationNotFound()   => "The prestation was not found."
      case CompanyAlreadyExists() =>
        "A company with this name already exists."
      case TherapistAlreadyExists() =>
        "This trigram is already used by another therapist."
      case PatientAlreadyExists() =>
        "A patient with the same name and date of birth already exists."
      case CompanyNotFound() => "The company was not found."
      case InvalidCompany()  =>
        "A company needs a name and a complete address."
      case InvalidTherapist() =>
        "A therapist needs a first name and a last name."
      case InvalidPatient(fields) =>
        s"Missing: ${fields.map(fieldLabel).mkString(", ")}."
      case InvalidInput(message)    => message
      case DemoDataBeingGenerated() =>
        "Demo data is already being generated. Please wait."
      case NotYetCovered() =>
        "The figures are behind the latest changes. They update at the next one."

      case _ =>
        // The user gets a short text; the developer gets the whole error (what
        // it is, and its stack) in the browser console. Every error shown on
        // screen goes through here, so this is the one place to log it.
        dom.console.error(s"Unexpected error: $error")
        error.printStackTrace()
        "Something went wrong. Please try again."

  // The server names the fields as in the API; the user reads them in words
  private def fieldLabel(field: String): String =
    field match
      case "firstName" => "first name"
      case "lastName"  => "last name"
      case other       => other
