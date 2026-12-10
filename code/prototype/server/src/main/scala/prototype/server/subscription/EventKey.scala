package prototype.server.subscription

/** Reads what patterns match on from an event of type `E`. */
trait EventKey[E]:

  /** The event's type name */
  def eventType(event: E): String

  /** The keys the event is about */
  def keys(event: E): Set[Key]
end EventKey
