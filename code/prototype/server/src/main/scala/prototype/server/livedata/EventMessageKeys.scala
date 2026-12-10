package prototype.server.livedata

import prototype.api.EventMessage
import prototype.server.subscription.{EventKey, Key}

/** Reads the type and keys of an `EventMessage`. */
object EventMessageKeys:

  /** An event's keys are its tags */
  given EventKey[EventMessage] = new EventKey[EventMessage]:
    override def eventType(event: EventMessage): String = event.eventType

    override def keys(event: EventMessage): Set[Key] =
      event.tags.map(Key.fromTag).toSet
  end given
