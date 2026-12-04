package prototype.client.views.components

/** Where a form stands after the user saved it. */
enum FormPhase:

  /** Being filled in: nothing sent yet */
  case Editing

  /** Sent: waiting for the server's answer */
  case Sending

  /** Saved: waiting for the page to show the change */
  case WaitingToShow

  /** Saved, but the page has not shown the change after `SaveFlow.lateTimeout`
    */
  case Late

  /** The server refused or failed: the message to show */
  case Error(message: String)

  /** Finished: the page shows the change, or the server gave nothing to wait
    * for
    */
  case Done
