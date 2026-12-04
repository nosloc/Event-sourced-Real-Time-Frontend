package prototype.client.views.admin

import scala.util.Try

import cats.effect.*

import prototype.api.Cursor
import prototype.client.views.components.{
  FormActions,
  FormPhase,
  FormRow,
  SaveFlow
}

import com.raquo.laminar.api.L.*
import smithy4s.time.LocalDate

object PatientForm:
  // Used to represent the form state on save
  final case class PatientDraft(
      firstName: String,
      lastName: String,
      dateOfBirth: LocalDate
  )

  final case class PatientFormState(
      firstName: String = "",
      lastName: String = "",
      dateOfBirth: String = "",
      showErrors: Boolean = false
  ):
    def firstNameError: Option[String] =
      Option.when(firstName.trim.isEmpty)("Enter a first name")

    def lastNameError: Option[String] =
      Option.when(lastName.trim.isEmpty)("Enter a last name")

    // A date input gives yyyy-mm-dd, or an empty text when it is not a date
    private def parsedDate: Option[LocalDate] =
      dateOfBirth.split("-").toList.map(_.toIntOption) match
        case List(Some(y), Some(m), Some(d)) =>
          Try(LocalDate(y, m, d)).toOption
        case _ => None

    def dateOfBirthError: Option[String] =
      Option.when(parsedDate.isEmpty)("Pick a date of birth")

    val toDraft: Option[PatientDraft] =
      for date <- parsedDate
      yield PatientDraft(firstName.trim, lastName.trim, date)

    def displayError(
        error: PatientFormState => Option[String]
    ): Option[String] =
      error(this).filter(_ => showErrors)

  def apply(
      initialState: PatientFormState,
      saveFunction: PatientDraft => IO[Cursor],
      shown: Cursor => Signal[Boolean],
      onSuccess: () => Unit,
      onCancel: () => Unit
  ): HtmlElement =

    val phaseVar: Var[FormPhase] = Var(FormPhase.Editing)
    val saveErrorS: Signal[Option[String]] = phaseVar.signal.map {
      case FormPhase.Error(msg) => Some(msg)
      case _                    => None
    }
    val stateVar: Var[PatientFormState] = Var(initialState)

    def errorS(
        error: PatientFormState => Option[String]
    ): Signal[Option[String]] =
      stateVar.signal.map(_.displayError(error))

    form(
      onSubmit.preventDefault --> { _ =>
        stateVar.update(_.copy(showErrors = true))
      },
      onSubmit.preventDefault.compose(submits =>
        SaveFlow(
          submits
            .sample(stateVar.signal)
            // The names are checked too, not only the date
            .filter(s => s.firstNameError.isEmpty && s.lastNameError.isEmpty)
            .map(_.toDraft)
            .collect { case Some(draft) => draft },
          saveFunction(_).map(Some(_)),
          shown
        )
      ) --> phaseVar.writer,
      phaseVar.signal.changes.filter(_ == FormPhase.Done).mapToUnit --> { _ =>
        onSuccess()
      },
      div(
        cls := "form__pair",
        FormRow.input(
          "First name",
          "text",
          stateVar.zoomLazy(_.firstName)((state, v) =>
            state.copy(firstName = v)
          ),
          errorS(_.firstNameError)
        ),
        FormRow.input(
          "Last name",
          "text",
          stateVar.zoomLazy(_.lastName)((state, v) => state.copy(lastName = v)),
          errorS(_.lastNameError)
        )
      ),
      FormRow.input(
        "Date of birth",
        "date",
        stateVar.zoomLazy(_.dateOfBirth)((state, v) =>
          state.copy(dateOfBirth = v)
        ),
        errorS(_.dateOfBirthError)
      ),
      child.maybe <-- saveErrorS.map(
        _.map(msg => div(cls := "banner banner--error", msg))
      ),
      FormActions.lateWarning(phaseVar.signal),
      FormActions(phaseVar.signal, "Create", onCancel)
    )
  end apply
end PatientForm
