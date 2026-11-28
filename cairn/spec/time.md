---
cairn: spec
capability: time
status: current
---

# Time tracking

Time spent on a task is kept as time entries tied to it, in the calendar each account's `time.collection` names, and nowhere else. No timer is kept: a start and a stop are two appended events and what runs is read from them, as unfog 1.x read it from its log. The model is src/time/entry.rs, the calendars src/time/place.rs, the verbs src/time/ (`task start`, `task stop`, `task status`, `worktime`).

### Requirement: Time entries

A time entry SHALL be a VEVENT tied to its task by `RELATED-TO` the task's `UID` (the default `PARENT` relation), carrying `UID`, `DTSTAMP`, `DTSTART`, the task's `SUMMARY` and `TRANSP:TRANSPARENT`, its times written in UTC. It is finished when it carries an end, a `DURATION` being one as a `DTEND` is, and a start when it carries none. unfog SHALL write no VJOURNAL.

When reading, a VEVENT SHALL be an entry when it carries `TRANSP:TRANSPARENT` and a `RELATED-TO` naming a task of the scope; every other component, a VJOURNAL included, SHALL count nothing and be left alone, never rewritten nor removed. An event whose end does not read (a whole day, a duration naming a year) SHALL be left alone. Times SHALL be read in their `TZID` zone, else the local one.

`time.collection` SHOULD name a calendar of its own, holding nothing but time entries.

#### Scenario: A meeting is not an entry
- GIVEN `time.collection` holding a one-hour meeting, `DTSTART`, `DURATION:PT1H` and `RELATED-TO:agenda-doc-42`, opaque
- WHEN `unfog task start <TASK>`, `unfog task stop` and `unfog worktime` run
- THEN the meeting counts nothing, and its bytes are as they were

#### Scenario: A journal is not an entry
- GIVEN `time.collection` holding a VJOURNAL related to task A, `DTSTART` 09:00 and `CATEGORIES:start`
- WHEN `unfog task status` then `unfog worktime` run
- THEN nothing runs, A counts no time, and the VJOURNAL's bytes are as they were

### Requirement: Entries live in the backends

A time entry SHALL be kept in the calendar `time.collection` names, of the account `time.account` names, else of the task's own, on that account's backend, and nowhere else: unfog SHALL keep no entry nor timer outside its backends, and SHALL take no owner role on a pimdir store to write one. Offline, a pimdir store is the backend. `task start` and `import` on an account naming no `time.collection` SHALL fail coded `time-collection-missing`, naming the key, before anything is written. The calendar has to take VEVENT, which a tasklist `tasklist create` makes on CalDAV does not. A collection on the pimdir backend SHALL list its pending adds, so an entry counts before a sync.

#### Scenario: Tracking with no calendar named
- GIVEN an account naming no `time.collection`
- WHEN `unfog --json task start <TASK>` runs
- THEN it fails coded `time-collection-missing` naming `time.collection`, and nothing is written

#### Scenario: A start and a stop on pimdir
- GIVEN an account on the pimdir backend whose `time.collection` is a calendar of the store
- WHEN `unfog task start A` runs at 09:00, `unfog task start B` at 10:00 and `unfog task stop` at 10:30, with no sync between
- THEN the queue holds four adds, two starts and two finished entries, nothing runs, `unfog worktime` reports 1h30, and the store's local time collection holds nothing

### Requirement: Starts and stops are appended

`unfog task start <TASK>` SHALL add a start to `time.collection`: an event of the `UID` `<task UID>-<start in Unix seconds>-start`, `DTSTART` the instant, no end. `unfog task stop` SHALL add the finished entry beside it, of the `UID` `<task UID>-<start in Unix seconds>`, the start's `DTSTART` and `DTEND` the instant of the stop, and SHALL edit nothing. Each is one write, an `add` on pimdir, so a stop needs no sync to have applied its start. A start SHALL be closed when a finished entry of the same task with the same `DTSTART` exists, and its task SHALL run otherwise; a start whose finished entry was written runs no more, so a stop run again after a stop that died before answering writes nothing twice.

`task start` and `task stop` SHALL remove each closed start whose finished entry sits in the same calendar, both live items (neither a create a pimdir store still queues), the start's `UID` the finished entry's followed by `-start`: the finished entry says all the start said, and only a start unfog wrote goes. A removal that fails SHALL be a warning, never a failure: a closed start counts nothing. They SHALL remove or rewrite no other event.

#### Scenario: A start and a stop
- GIVEN an account whose `time.collection` is a vdir directory
- WHEN `unfog task start A` runs at 09:00 and `unfog task stop` at 10:30
- THEN the calendar holds the start, its bytes as written, and a finished entry from 09:00 to 10:30, and `unfog worktime` reports 1h30
- AND once `unfog task start B` runs, the calendar holds the finished entry and B's start alone

#### Scenario: A stop run again
- GIVEN a start of A at 09:00 a stop closed at 10:00
- WHEN `unfog task stop` runs again
- THEN it stops nothing, and the calendar holds one finished entry

#### Scenario: A start seen from another machine
- GIVEN a start of task A another machine wrote and a sync brought
- WHEN `unfog task status` runs, then `unfog task stop`
- THEN status lists A since that start, and the stop adds its finished entry

#### Scenario: A closed start on pimdir
- GIVEN a start and its finished entry, both still queued creates of a pimdir store
- WHEN `unfog task stop` runs, then a sync applies the queue, then `unfog task stop` runs again
- THEN the first stop queues no remove, and the second queues the start's

### Requirement: One running entry

`unfog task start <TASK>` SHALL stop every running start of every account first, as `task stop` does, start nothing when one of those stops fails, and refuse a task already running. `unfog task stop` SHALL stop every running start, `unfog task stop <TASK>` that task's alone, failing when it does not run. `unfog task status` SHALL list the running starts and since when. One machine runs one task at a time; a sync MAY bring a second start another machine wrote, which the next start or stop closes.

#### Scenario: A start stops the running one
- GIVEN a start of task A at 09:00 with no finished entry, in another account
- WHEN `unfog task start B` runs at 10:00
- THEN A gains a finished entry from 09:00 to 10:00 in the `time.collection` of its account, and only B runs

### Requirement: Worktime

`unfog worktime` SHALL sum the finished entries of each account's `time.collection`, each once by `UID`, and each running start up to now; `--since` and `--until` (a day at local midnight or an RFC 3339 instant) SHALL cut entries to that span, and `--category` (repeated) keep the tasks carrying every category named. It SHALL report the time per task, per category (the reserved values aside, a task counting in each of its categories, categories compared after the Unicode default lowercase mapping and a trim, the first spelling met shown) and in total.

#### Scenario: Two spellings are one category
- GIVEN 1h on a task carrying `Work` and 30m on one carrying `work`
- WHEN `unfog worktime` runs
- THEN it reports one category row of 1h30

#### Scenario: Time entries in another account's calendar
- GIVEN an account whose `time.account` names another account holding its `time.collection`
- WHEN `unfog -a <ACCOUNT> task start <TASK>` then `unfog -a <ACCOUNT> task stop` run
- THEN both entries land in the other account's calendar, and `unfog -a <ACCOUNT> worktime` counts them
