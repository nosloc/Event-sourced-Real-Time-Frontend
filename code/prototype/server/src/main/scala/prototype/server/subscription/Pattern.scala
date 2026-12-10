package prototype.server.subscription

/** The values a pattern accepts: all of them, or those of a set. */
enum Match[+A]:

  /** Every value */
  case All

  /** Only these values */
  case AnyOf[A](items: Set[A]) extends Match[A]

  /** Whether it accepts the value */
  def include[B >: A](item: B): Boolean =
    this match
      case All          => true
      case AnyOf(items) => items.exists(_ == item)

  /** Whether it accepts at least one of the values */
  def includeAnyOf[B >: A](values: Set[B]): Boolean =
    this match
      case All          => true
      case AnyOf(items) => items.exists(values.contains)
end Match

/** The events of some types that have at least one of some keys. */
final case class Pattern[E: EventKey](
    eventTypes: Match[String],
    keys: Match[Key]
):
  private val eventKey = summon[EventKey[E]]

  /** Whether the event's type is in `eventTypes` and one of its keys in `keys`
    */
  def matches(event: E): Boolean =
    eventTypes.include(eventKey.eventType(event)) &&
      keys.includeAnyOf(eventKey.keys(event))
end Pattern
