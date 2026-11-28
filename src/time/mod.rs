//! # Time tracking
//!
//! `task start`, `task stop`, `task status` and `worktime`: time spent on
//! a task, kept as time entries tied to it by `RELATED-TO` in the calendar
//! each account's `time.collection` names ([`place`]), the event shape of
//! pimdir conventions/gtd.md §2.
//!
//! No timer is kept anywhere. A start and a stop are two appended events,
//! a start and the finished entry beside it, and what runs is read from
//! them, as unfog 1.x read it from its log: nothing is ever edited, so a
//! stop needs no sync to have applied its start. One task runs at a time
//! across every account: a start stops the running one first.

pub mod entry;
pub mod place;
pub mod track;
pub mod worktime;

use std::collections::{HashMap, HashSet};

use anyhow::{Context, Result};
use jiff::{Timestamp, tz::TimeZone};
use log::warn;
use schemars::JsonSchema;
use serde::Serialize;

use crate::{
    scope::Scope,
    time::{
        entry::{TimeEntry, entry_uid, event, parse},
        place::TimePlace,
    },
};

/// A time entry found in a scope, with the calendar holding it.
#[derive(Clone, Debug)]
pub struct Found {
    /// The calendar holding it.
    pub place: TimePlace,
    /// The entry.
    pub entry: TimeEntry,
}

/// Every time entry of a scope.
#[derive(Clone, Debug, Default)]
pub struct Collected {
    /// The entries, each `UID` once.
    pub entries: Vec<Found>,
}

impl Collected {
    /// The starts no finished entry closes: what runs.
    pub fn running(&self) -> Vec<Found> {
        self.entries
            .iter()
            .filter(|found| found.entry.is_start() && !self.closed(&found.entry))
            .cloned()
            .collect()
    }

    /// What a report counts: every finished entry, and every start no
    /// finished entry closes.
    pub fn counted(&self) -> Vec<&Found> {
        self.entries
            .iter()
            .filter(|found| !found.entry.is_start() || !self.closed(&found.entry))
            .collect()
    }

    /// The starts to remove: closed by a finished entry of the same
    /// calendar, both live items (neither a create a pimdir store still
    /// queues), the start's `UID` the finished entry's followed by
    /// `-start`, so only a start unfog wrote goes.
    pub fn sweepable(&self) -> Vec<&Found> {
        self.entries
            .iter()
            .filter(|start| {
                start.entry.is_start()
                    && start.entry.item.id.is_some()
                    && self.entries.iter().any(|finished| {
                        finished.place == start.place
                            && finished.entry.item.id.is_some()
                            && start.entry.is_closed_by(&finished.entry)
                            && start.entry.uid == format!("{}-start", finished.entry.uid)
                    })
            })
            .collect()
    }

    /// Whether a finished entry of the scope closes `start`.
    fn closed(&self, start: &TimeEntry) -> bool {
        self.entries
            .iter()
            .any(|finished| start.is_closed_by(&finished.entry))
    }
}

/// Every time entry of the calendar of every account of the scope.
///
/// A calendar two accounts share (one `time.account`) is read once, and
/// an entry counts only when it relates to a task of the scope: the
/// calendar may hold other events, someone else's time among them.
pub fn collect(scope: &mut Scope) -> Result<Collected> {
    let mut places: Vec<TimePlace> = Vec::new();

    for index in 0..scope.accounts.len() {
        if scope.accounts[index].extra {
            continue;
        }

        if let Some(place) = TimePlace::of(scope, index)?
            && !places.contains(&place)
        {
            places.push(place);
        }
    }

    let mut collected = Collected::default();

    if places.is_empty() {
        return Ok(collected);
    }

    let tasks: HashMap<String, usize> = scope
        .tasks()?
        .into_iter()
        .map(|found| (found.task.uid, found.account))
        .collect();
    let mut seen = HashSet::new();

    for place in places {
        let items = place.list(scope.client(place.account))?;

        for entry in parse(items) {
            if !tasks.contains_key(&entry.task) || !seen.insert(entry.uid.clone()) {
                continue;
            }

            collected.entries.push(Found {
                place: place.clone(),
                entry,
            });
        }
    }

    Ok(collected)
}

/// Stops the start `found` at `now`: adds the finished entry beside it,
/// from its start to `now`, under the `UID` [`entry_uid`] mints, and
/// edits nothing. A start the calendar holds a finished entry for is not
/// running, so a stop repeated after a crash writes nothing twice.
pub fn stop(scope: &mut Scope, found: &Found, now: Timestamp) -> Result<TimeEntry> {
    let start = &found.entry;
    let uid = entry_uid(&start.task, start.start);
    let contents = event(
        &uid,
        &start.task,
        &start.summary,
        start.start,
        Some(now),
        now,
    );

    let client = scope.client(found.place.account);
    found
        .place
        .create(client, contents.clone())
        .with_context(|| {
            format!(
                "Write the finished time entry of task `{}`; it still runs",
                start.task
            )
        })?;

    Ok(TimeEntry {
        uid,
        end: Some(now),
        item: entry::RawItem {
            id: None,
            etag: None,
            contents,
        },
        ..start.clone()
    })
}

/// Removes every start `collected` finds closed and live, a warning
/// standing for a removal that fails: a closed start counts nothing, so
/// one left behind is untidy, never wrong.
pub fn sweep(scope: &mut Scope, collected: &Collected) {
    for found in collected.sweepable() {
        let Some(id) = found.entry.item.id.as_deref() else {
            continue;
        };

        let client = scope.client(found.place.account);
        let etag = found.entry.item.etag.as_deref();

        if let Err(err) = found.place.delete(client, id, etag) {
            warn!(
                "cannot remove the closed start {}: {err:#}",
                found.entry.uid
            );
        }
    }
}

/// One time entry as a report shows it.
#[derive(Clone, Debug, Serialize, JsonSchema)]
#[serde(rename_all = "camelCase")]
pub struct TimeEntryRow {
    /// The `UID` of the task worked on.
    pub task: String,
    /// The task's summary.
    pub summary: String,
    /// When the work started, RFC 3339 in UTC.
    pub start: String,
    /// When it stopped, `null` while it runs.
    pub end: Option<String>,
    /// How long it ran, in seconds, up to now for a running one.
    pub seconds: i64,
    /// The account whose calendar holds it.
    pub account: String,
    /// The calendar holding it.
    pub place: String,
}

impl TimeEntryRow {
    /// The row of `entry`, kept in `place`, a running one counted up to
    /// `now`.
    pub fn new(scope: &Scope, place: &TimePlace, entry: &TimeEntry, now: Timestamp) -> Self {
        let end = entry.end.unwrap_or(now);

        Self {
            task: entry.task.clone(),
            summary: entry.summary.clone(),
            start: entry.start.to_string(),
            end: entry.end.map(|end| end.to_string()),
            seconds: end
                .as_second()
                .saturating_sub(entry.start.as_second())
                .max(0),
            account: scope.name(place.account).to_owned(),
            place: place.describe(scope),
        }
    }

    /// When the work started, in the local zone, to the minute.
    pub fn local_start(&self) -> String {
        local(&self.start)
    }
}

/// An RFC 3339 instant in the local zone, to the minute.
pub fn local(instant: &str) -> String {
    match instant.parse::<Timestamp>() {
        Ok(at) => at
            .to_zoned_datetime(TimeZone::system())
            .strftime("%Y-%m-%d %H:%M")
            .to_string(),
        Err(_) => instant.to_owned(),
    }
}

/// A duration in seconds as hours and minutes: `2h05`, `45m`.
pub fn duration(seconds: i64) -> String {
    let minutes = seconds.max(0) / 60;

    match minutes / 60 {
        0 => format!("{minutes}m"),
        hours => format!("{hours}h{:02}", minutes % 60),
    }
}

#[cfg(all(test, any(feature = "vdir", feature = "pimdir")))]
mod tests;
