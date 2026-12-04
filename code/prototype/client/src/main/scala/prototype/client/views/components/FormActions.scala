package prototype.client.views.components

import com.raquo.laminar.api.L.*

/** What a saving form shows from its `FormPhase`: the late warning and the two
  * buttons.
  */
object FormActions:

  /** Shown once a saved change is late: not an error, the save succeeded */
  def lateWarning(phaseS: Signal[FormPhase]): Mod[HtmlElement] =
    child.maybe <-- phaseS.map {
      case FormPhase.Late =>
        Some(
          div(
            cls := "banner banner--warning",
            "Saved. It may take a moment to appear."
          )
        )
      case _ => None
    }

  /** Cancel (Close once sent) and the submit button, labelled by the phase */
  def apply(
      phaseS: Signal[FormPhase],
      submitLabel: String,
      onCancel: () => Unit
  ): HtmlElement =
    div(
      cls := "form__actions",
      button(
        typ := "button", // "submit" is the default in HTML
        cls := "btn",
        child.text <-- phaseS.map {
          case FormPhase.Editing | FormPhase.Error(_) => "Cancel"
          case _                                      => "Close"
        },
        disabled <-- phaseS.map(_ == FormPhase.WaitingToShow),
        onClick --> { _ => onCancel() }
      ),
      button(
        typ := "submit",
        cls := "btn btn--primary",
        child.text <-- phaseS.map {
          case FormPhase.Editing | FormPhase.Error(_) => submitLabel
          case FormPhase.Late                         => "Saved"
          case _                                      => "Saving..."
        },
        disabled <-- phaseS.map {
          case FormPhase.Editing | FormPhase.Error(_) => false
          case _                                      => true
        }
      )
    )
end FormActions
