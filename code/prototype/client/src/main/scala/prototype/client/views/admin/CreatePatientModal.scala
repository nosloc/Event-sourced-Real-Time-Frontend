package prototype.client.views.admin

import prototype.api.Cursor
import prototype.client.Api
import prototype.client.views.admin.PatientForm.PatientFormState
import prototype.client.views.components.Modal

import com.raquo.laminar.api.L.*

object CreatePatientModal:
  def apply(
      showCreatePatientModalVar: Var[Boolean],
      shown: Cursor => Signal[Boolean]
  ): Mod[HtmlElement] =
    child.maybe <-- showCreatePatientModalVar.signal.map(isOpen =>
      Option.when(isOpen) {
        // Fresh state each time the modal opens
        Modal(
          title = "New patient",
          onClose = () => showCreatePatientModalVar.set(false)
        )(
          PatientForm(
            initialState = PatientFormState(),
            saveFunction = draft =>
              Api.patients
                .createPatient(
                  draft.firstName,
                  draft.lastName,
                  draft.dateOfBirth
                )
                .map(_.cursor),
            shown = shown,
            onSuccess = () => {
              showCreatePatientModalVar.set(false)
            },
            onCancel = () => showCreatePatientModalVar.set(false)
          )
        )
      }
    )
end CreatePatientModal
