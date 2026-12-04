package prototype.shared

import prototype.api.Cursor

object Cursors:

  /** Before every event: the cursor an empty read model answers with. Matches
    * P4S's `ReadCursor.Start`.
    */
  val Start: Cursor = Cursor(commitGroup = 0L, position = -1L)

  /** After every event: the cursor of a value that depends on no event, so is
    * never behind (a plain signal seen as a live value).
    */
  val End: Cursor =
    Cursor(commitGroup = Long.MaxValue, position = Long.MaxValue)

  /** The event store's delivery order: by commit group, then by position. Must
    * match P4S's `Ordering[ReadCursor]`. Use with
    * `import prototype.shared.Cursors.given`.
    */
  given ordering: Ordering[Cursor] =
    Ordering.by(cursor => (cursor.commitGroup, cursor.position))

  /** A cursor as text, `commitGroup.position`: how a request carries it (the
    * API's `CursorText`). Read back with `decode`.
    */
  def encode(cursor: Cursor): String =
    s"${cursor.commitGroup}.${cursor.position}"

  /** The cursor `encode` wrote, or None when the text is not one. */
  def decode(text: String): Option[Cursor] =
    text.split('.') match
      case Array(commitGroup, position) =>
        for
          group <- commitGroup.toLongOption
          pos <- position.toLongOption
        yield Cursor(commitGroup = group, position = pos)
      case _ => None
