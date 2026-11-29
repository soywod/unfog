---
cairn: spec
capability: backends
status: current
---

# Backends

Where unfog keeps tasks: CalDAV through io-webdav, a vdir directory, and a pimdir store through io-pimdir, each behind its own cargo feature (src/caldav/, src/vdir/, src/pimdir/).

### Requirement: Backends

The CalDAV, vdir and pimdir backends SHALL store a task's iCalendar bytes verbatim and return them verbatim, as calendula's do. Without `-b/--backend` (`auto`), the first block the account configures SHALL win, in the order vdir, pimdir, CalDAV; a block of a backend this build leaves out SHALL stop `auto` rather than be passed over, refused coded `backend-not-built` naming the cargo feature and the account's built backend `--backend` reaches instead, so a configuration reaches the same backend in every build or fails saying why. In a scope spanning several accounts such an account SHALL be kept as an item error of the listing (commands, Every key prints), the scope refused by it when no other account is left. `-b` SHALL take `auto` and every backend unfog knows, built or not, its help listing them: a value none is spelled, or a backend this build leaves out, SHALL be a refused command line (exit 2), the latter naming its cargo feature.

#### Scenario: A block left out of the build comes first
- GIVEN a build without pimdir and an account carrying a `pimdir` block then a `caldav` one
- WHEN `unfog --json tasklist list` runs
- THEN it fails coded `backend-not-built`, naming `--features pimdir` and `--backend caldav`, and nothing connects

### Requirement: CalDAV writes reach the calendar named

On CalDAV a calendar SHALL be addressed by the id io-webdav lists it under: the last segment of its href under the home, its path for one outside it (Google keeps each at `/caldav/v2/<calendar>/events/`), so a write reaches the calendar named. unfog SHALL refuse to create or move a VTODO into a calendar whose `supported-calendar-component-set` names components but not VTODO, saying it takes no tasks. A request meeting a connection the server closed SHALL be sent once more over a new connection (io-webdav's client does). A move within one account SHALL be a WebDAV `MOVE` of the task, then a write of its new body there, keeping its resource name; a server answering `MOVE` with 404, 405 or 501 (Google) SHALL see a create in the target, then the source removed once that create was accepted.

#### Scenario: A capture into an events calendar
- GIVEN a CalDAV calendar stating `VEVENT` alone
- WHEN `unfog gtd capture -l <CALENDAR> Call Bob` runs
- THEN it fails saying the calendar takes no tasks, and the server holds nothing new

#### Scenario: A task moved on a server keeping one UID per account
- GIVEN a task in calendar A of a Fastmail account, which refuses a create of a UID another calendar of the account holds
- WHEN `unfog gtd clarify <TASK> --next --to B` runs
- THEN the task is moved into B under its resource name with its clarified body, and A holds nothing

### Requirement: CalDAV locates its home-set two ways

The `caldav` block SHALL offer exactly two mutually exclusive routes, `server` and `home`, and unfog SHALL resolve no domain through DNS. `server` names the context root the principal and home-set walk starts from, a full URL, a bare domain or `domain:port`, read as `https` without a scheme; a `server` naming an `https` origin (no path) SHALL be probed at `.well-known/caldav` (RFC 6764 §5) and the walk SHALL start from the redirect target when the server answers one over `https`, a redirect to another scheme ignored with a warning and a failed probe leaving the origin as it is. `home` pins the home-set outright. A block carrying both SHALL be refused before anything connects, and a `caldav.discover` key SHALL fail the load as an unknown field.

### Requirement: pimdir writes hold the staging lock

A pimdir write carrying a body SHALL hand the body and the action naming it to one producer call (`PimdirProducer::enqueue_with_body`), which removes every `X-PIMDIR-` property from a task's body (pimdir STORAGE §18), so unfog asks a performer for nothing, runs the capability gate and, for an `add`, the duplicate check on the bytes in hand, then writes the body and enqueues the action under that producer's shared staging lock on objects.lock (pimdir STORAGE §8): no collector unlinks a body before its row pins it, and a refused write leaves no body in objects/. The partial supports the gate passed the action with, those the body asks for (`calendar.scheduling` for a task naming an `ORGANIZER` and an `ATTENDEE`) included, SHALL each be logged as a warning. A `remove` SHALL name, as an `update` does, the body it read (`if_match`), so the owner parks a delete of a task a sync changed since.

#### Scenario: A collector runs while a capture is staged
- GIVEN a pimdir store whose collector holds objects.lock
- WHEN `unfog gtd capture Call Bob` stages its add
- THEN no body is written until the collector lets go, and the add then lands with its body

#### Scenario: A refused create leaves nothing behind
- GIVEN a pimdir calendar holding a task
- WHEN `unfog task add` stages another body carrying that task's `UID`
- THEN the command fails with `item-duplicate`, and objects/ holds what it held before

### Requirement: account check takes both pimdir roles

`account check` on pimdir SHALL open the store as a reader, then open a producer and probe it (`PimdirProducer::probe`), which takes and releases the staging lock without waiting and the database's write lock, writing nothing into the store. A store a write cannot reach fails the check rather than the first write, with io-pimdir's code: a collector holding the staging lock fails it at once with `store-busy`, and the check leaves nothing in objects/.

### Requirement: pimdir status shows parked writes

`unfog pimdir status` SHALL report, per calendar of the account, how many items it holds, how many carry a local body, how many creates are queued and how many writes the store's owner parked (pimdir STORAGE §15.2), then list each parked write of those calendars in queue order with its queue row (`row`), tasklist, action, the instant it was queued and the error that parked it.

#### Scenario: A duplicate create is parked
- GIVEN a pimdir calendar holding a task, and a second add of the same `UID` staged into it by a producer that does not refuse it
- WHEN the store's sync drains the queue, then `unfog pimdir status` runs
- THEN the calendar's row counts one parked write, and the list names the `add` and why it was parked

### Requirement: A pimdir edit names the body it read

A pimdir update gated on the version read (`If-Match`) SHALL state that version as the body it replaces (`PimdirAction::Update { if_match }`, pimdir STORAGE §15.3), so the store's owner parks it, listed by `pimdir status` and `gtd review`, when a sync replaced that body before the queue drained, rather than overwrite a change the edit never saw. An update given no version SHALL state none and apply over whatever the item holds.

#### Scenario: A sync changes the task an edit was staged against
- GIVEN a pimdir task a sync landed, and `unfog task done <TASK>` staging its update against the body it read
- WHEN a sync lands a change of that task, then drains the queue
- THEN the task keeps the sync's change, and `unfog pimdir status` lists the parked `update` with why
