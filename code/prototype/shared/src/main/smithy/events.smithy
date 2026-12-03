$version: "2.0"

namespace prototype.api

// A point in the order the event store delivers events in: by commit group,
// then by position (P4S's `ReadCursor`). Compare with `Cursors.ordering`, never
// by position alone: a late commit can carry a lower position
structure Cursor {
    @required
    commitGroup: Long

    @required
    position: Long
}

// Sent on each event stream at a fixed period, even when no event comes: the
// browser knows the link is alive, and how far the store is. It proves the
// link, not the database: it is sent even when the head cannot be read
structure Heartbeat {
    // The store's head (its highest position) when the heartbeat was sent;
    // none when the server could not read it
    head: Long

    // The server's time when the heartbeat was sent
    @required
    at: Timestamp
}

// A cursor as text, for a request: `Cursors.encode` writes it, `Cursors.decode`
// reads it. Text on the wire, so a store whose cursor is not a pair keeps the
// same API
string CursorText

// The read models a value is computed from have not applied every event up to
// the request's `after` cursor yet: nothing was computed, ask again later
@error("server")
@httpError(503)
structure NotYetCovered {}

// An `after` that `Cursors.decode` cannot read
@error("client")
@httpError(400)
structure InvalidCursor {}

// One event as the API gives it out, in a history page or on the live
// stream: its metadata, and the event itself as JSON
structure EventMessage {
    @required
    cursor: Cursor

    @required
    eventId: String

    @required
    eventType: String

    @required
    recordedAt: Timestamp

    @required
    tags: EventTags

    @required
    payload: String
}

list EventMessages {
    member: EventMessage
}

// What a list adds to its snapshot: the events of the read model's types after
// the snapshot's cursor that were deliverable when the list was read, and the
// cursor the answer is complete up to
structure CatchUp {
    // In delivery order
    @required
    events: EventMessages

    // The last of `events`, or the snapshot's cursor when there are none
    @required
    head: Cursor
}

list EventTags {
    member: String
}
