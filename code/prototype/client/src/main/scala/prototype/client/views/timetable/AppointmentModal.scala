package prototype.client.views.timetable

import prototype.api.*
import prototype.client.Api
import prototype.client.views.components.{
  FormActions,
  FormPhase,
  Modal,
  SaveFlow
}
import prototype.client.views.timetable.AppointmentForm.AppointmentFormState

import com.raquo.laminar.api.L.*

object AppointmentModal:
  def apply(
      selectedAppointmentIdVar: Var[Option[AppointmentId]],
      selectedAppointmentS: Signal[Option[Appointment]],
      therapistListS: Signal[List[Therapist]],
      patientListS: Signal[List[Patient]],
      shown: Cursor => Signal[Boolean]
  ): Mod[HtmlElement] =
    child.maybe <-- selectedAppointmentS
      .split(_.appointmentId) { (apptId, _, apptS) =>
        {
          val editingVar: Var[Boolean] = Var(false)

          // Var holding whether the prestations view is being shown
          val showPrestationsVar: Var[Boolean] = Var(false)

          // Signal indicating whether the modal is in normal mode
          val showNormalRowsS: Signal[Boolean] =
            showPrestationsVar.signal
              .combineWith(editingVar.signal)
              .map {
                case (false, false) => true
                case _              => false
              }
              .distinct

          // Signal holding wether the modal is in edit mode
          val showEditFormS: Signal[Boolean] =
            showPrestationsVar.signal
              .combineWith(editingVar.signal)
              .map {
                case (false, true) => true
                case _             => false
              }
              .distinct

          val titleS: Signal[String] =
            editingVar.signal.combineWith(showPrestationsVar).map {
              case (_, true)  => "Appointment's prestations"
              case (true, _)  => "Edit Appointment"
              case (false, _) => "Appointment details"
            }

          Modal(
            titleS = titleS,
            onClose = () => {
              selectedAppointmentIdVar.set(None)
            }
          )(
            child.maybe <-- showNormalRowsS.map {
              Option.when(_)(
                renderRows(
                  apptId,
                  apptS,
                  editingVar,
                  showPrestationsVar,
                  therapistListS,
                  patientListS,
                  shown
                )
              )
            },
            // When in edit mode no real time changes are reflected directly, so we use the withCurrentValueOf to get the appointment at the moment of entering edit mode
            child.maybe <-- showEditFormS.withCurrentValueOf(apptS).map {
              case (true, appt) =>
                Some(
                  renderEditForm(
                    editingVar,
                    appt,
                    shown,
                    therapistListS,
                    patientListS,
                    // Only what the form edits: a prestation added
                    // meanwhile is not overwritten by saving
                    apptS.map(current =>
                      editedFields(current) != editedFields(appt)
                    )
                  )
                )
              case _ => None
            },
            child.maybe <-- showPrestationsVar.signal.map {
              Option.when(_)(
                PrestationsView(
                  apptId,
                  apptS,
                  showPrestationsVar
                )
              )
            }
          )
        }
      }
  end apply

  // What the edit form can change
  private def editedFields(appt: Appointment) =
    (appt.timeRange, appt.appointmentType, appt.therapistIds, appt.patientIds)

  private def renderRows(
      apptId: AppointmentId,
      apptS: Signal[Appointment],
      editingVar: Var[Boolean],
      showPrestationsVar: Var[Boolean],
      therapistListS: Signal[List[Therapist]],
      patientListS: Signal[List[Patient]],
      shown: Cursor => Signal[Boolean]
  ): HtmlElement =
    div(
      appointmentDetailsRow(
        "Date",
        apptS.map(_.timeRange.start.toDate.dateToString)
      ),
      appointmentDetailsRow(
        "Start Time",
        apptS.map(_.timeRange.start.toDate.getTimeString)
      ),
      appointmentDetailsRow(
        "End Time",
        apptS.map(_.timeRange.end.toDate.getTimeString)
      ),
      appointmentDetailsRow(
        "Type",
        apptS.map(
          _.appointmentType.stringValue.toLowerCase
            .replace("_", " ")
            .capitalize
            .toString
        )
      ),
      appointmentDetailsListRow(
        "Therapists",
        therapistListS
          .combineWith(apptS)
          .map((therapists, appt) =>
            appt.therapistIds.map(id =>
              therapists
                .find(_.therapistId == id)
                .map(t => s"${t.firstName} ${t.lastName} (${id.value})")
                .getOrElse(id.value)
            )
          )
      ),
      appointmentDetailsListRow(
        "Patients",
        patientListS
          .combineWith(apptS)
          .map((patients, appt) =>
            appt.patientIds.map(id =>
              patients
                .find(_.id == id)
                .map(p => s"${p.firstName} ${p.lastName}")
                .getOrElse(id.value.toString)
            )
          ),
        emptyText = "None"
      ),
      renderModalActions(
        apptId,
        editingVar,
        showPrestationsVar,
        shown
      )
    )
  end renderRows

  private def appointmentDetailsRow(
      label: String,
      value: Signal[String]
  ): HtmlElement =
    div(
      cls := "modal__row",
      span(cls := "modal__label", label),
      span(cls := "modal__value", text <-- value)
    )
  end appointmentDetailsRow

  // A row whose value is a list, one entry per line (names are looked up, so
  // the entries arrive as a signal)
  private def appointmentDetailsListRow(
      label: String,
      entriesS: Signal[List[String]],
      emptyText: String = "-"
  ): HtmlElement =
    div(
      cls := "modal__row",
      span(cls := "modal__label", label),
      div(
        cls := "modal__value modal__value--list",
        children <-- entriesS.map {
          case Nil     => List(span(emptyText))
          case entries => entries.map(entry => span(entry))
        }
      )
    )
  end appointmentDetailsListRow

  // The modal closes by itself once the deletion shows: the selected
  // appointment is read from the source (see TimetableView)
  private def renderModalActions(
      appointmentId: AppointmentId,
      editingVar: Var[Boolean],
      prestationsVar: Var[Boolean],
      shown: Cursor => Signal[Boolean]
  ): HtmlElement =
    val phaseVar: Var[FormPhase] = Var(FormPhase.Editing)
    val idleS: Signal[Boolean] = phaseVar.signal.map {
      case FormPhase.Editing | FormPhase.Error(_) => true
      case _                                      => false
    }
    val errorS: Signal[Option[String]] = phaseVar.signal.map {
      case FormPhase.Error(msg) => Some(msg)
      case _                    => None
    }

    div(
      cls := "modal__actions",
      child.maybe <-- errorS.map(
        _.map(msg => div(cls := "banner banner--error", msg))
      ),
      FormActions.lateWarning(
        phaseVar.signal,
        "Deleted. It may take a moment to disappear."
      ),
      button(
        cls := "btn",
        "Prestations",
        onClick --> { _ => prestationsVar.set(true) },
        disabled <-- idleS.map(!_)
      ),
      button(
        cls := "btn",
        "Edit",
        onClick --> { _ => editingVar.set(true) },
        disabled <-- idleS.map(!_)
      ),
      button(
        cls := "btn",
        child.text <-- phaseVar.signal.map {
          case FormPhase.Editing | FormPhase.Error(_) => "Delete"
          case FormPhase.Late                         => "Deleted"
          case _                                      => "Deleting..."
        },
        onClick.compose(clicks =>
          SaveFlow(
            clicks.mapToUnit,
            _ =>
              Api.appointments
                .deleteAppointment(appointmentId)
                .map(res => Some(res.cursor)),
            shown
          )
        ) --> phaseVar.writer,
        disabled <-- idleS.map(!_)
      )
    )
  end renderModalActions

  private def renderEditForm(
      editingVar: Var[Boolean],
      appt: Appointment,
      shown: Cursor => Signal[Boolean],
      therapistListS: Signal[List[Therapist]],
      patientListS: Signal[List[Patient]],
      changesHappenedS: Signal[Boolean]
  ): HtmlElement =
    AppointmentForm(
      initialState = AppointmentFormState(
        date = appt.timeRange.start.toDate.dateToString,
        start = appt.timeRange.start.toDate.getTimeString,
        end = appt.timeRange.end.toDate.getTimeString,
        appointmentType = appt.appointmentType,
        therapistIds = appt.therapistIds,
        patientIds = appt.patientIds
      ),
      saveFunction = draft =>
        Api.appointments
          .updateAppointment(
            appt.appointmentId,
            draft.appointmentType,
            draft.therapistIds,
            draft.patientIds,
            draft.timeRange
          )
          .map(_.cursor),
      onSuccess = () => {
        editingVar.set(false)
      },
      shown = shown,
      onCancel = () => editingVar.set(false),
      submitLabel = "Submit",
      therapistListS = therapistListS,
      patientListS = patientListS,
      changesHappenedS = changesHappenedS
    )
  end renderEditForm
