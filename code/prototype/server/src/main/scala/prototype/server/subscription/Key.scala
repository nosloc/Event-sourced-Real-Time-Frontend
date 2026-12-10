package prototype.server.subscription

/** What an event is about, written `scope:value` like a P4S tag (for example
  * `therapist:ABC`). Two keys are equal when their texts are.
  */
opaque type Key = String

object Key:

  /** The key of `value` in `scope` */
  def apply(scope: String, value: String): Key = s"$scope:$value"

  /** The key of a tag's text */
  def fromTag(tag: String): Key = tag
