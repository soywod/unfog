//! # Start, stop, status
//!
//! The commands tracking the work on one task at a time.

use core::fmt;

use anyhow::{Result, bail};
use clap::Parser;
use jiff::Timestamp;
use pimalaya_cli::{printer::Printer, sanitize::text};
use schemars::JsonSchema;
use serde::Serialize;

use crate::{
    gtd::view::{item_errors, print_listing},
    scope::{Scope, Unreached},
    time::{
        TimeEntryRow, collect, duration,
        entry::{TimeEntry, event, start_uid},
        place::TimePlace,
        stop, sweep,
    },
};

/// Start working on a task.
///
/// Adds a start, an event without an end, to the calendar the task's
/// account names in `time.collection`. A task running in any account is
/// stopped first. Starts a stop closed are removed on the way.
///
/// JSON output: `{"started", "stopped": [...]}`, each a time entry.
#[derive(Debug, Parser)]
pub struct StartCommand {
    /// Task to start: its handle, or a prefix of its UID.
    #[arg(value_name = "TASK")]
    pub task: String,
}

impl StartCommand {
    pub fn execute(self, printer: &mut impl Printer, scope: Scope) -> Result<()> {
        self.execute_at(printer, scope, Timestamp::now())
    }

    /// Starts the task at `now`.
    pub fn execute_at(
        self,
        printer: &mut impl Printer,
        mut scope: Scope,
        now: Timestamp,
    ) -> Result<()> {
        let task = scope.find(&self.task)?;
        let place = TimePlace::required(&mut scope, task.account)?;
        let collected = collect(&mut scope)?;
        let running = collected.running();

        if let Some(found) = running
            .iter()
            .find(|found| found.entry.task == task.task.uid)
        {
            let row = TimeEntryRow::new(&scope, &found.place, &found.entry, now);
            bail!(
                "Task `{}` runs since {}; stop it first",
                task.task.uid,
                row.local_start()
            );
        }

        let mut stopped = Vec::with_capacity(running.len());
        for found in &running {
            let finished = stop(&mut scope, found, now)?;
            stopped.push(TimeEntryRow::new(&scope, &found.place, &finished, now));
        }

        let uid = start_uid(&task.task.uid, now);
        let summary = &task.task.summary;
        let contents = event(&uid, &task.task.uid, summary, now, None, now);
        place.create(scope.client(place.account), contents)?;
        sweep(&mut scope, &collected);

        let started = TimeEntry {
            uid,
            task: task.task.uid.clone(),
            summary: summary.clone(),
            start: now,
            end: None,
            item: Default::default(),
        };

        printer.out(StartOutput {
            started: TimeEntryRow::new(&scope, &place, &started, now),
            stopped,
        })
    }
}

/// What `start` did.
#[derive(Clone, Debug, Serialize, JsonSchema)]
#[serde(rename_all = "camelCase")]
pub struct StartOutput {
    /// The entry started.
    pub started: TimeEntryRow,
    /// The entries the start stopped first.
    pub stopped: Vec<TimeEntryRow>,
}

impl fmt::Display for StartOutput {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        for entry in &self.stopped {
            let summary = text(&entry.summary);
            writeln!(f, "Stopped `{summary}` after {}", duration(entry.seconds))?;
        }

        writeln!(
            f,
            "Started `{}` at {}, kept in {}",
            text(&self.started.summary),
            self.started.local_start(),
            text(&self.started.place)
        )
    }
}

/// Stop working.
///
/// Adds the finished entry beside the start of what runs, editing nothing.
/// Given a task, stops that task's alone, and fails when it does not
/// run.
///
/// JSON output: `{"stopped": [...]}`, each a time entry.
#[derive(Debug, Parser)]
pub struct StopCommand {
    /// Task to stop: its handle, or a prefix of its UID. Omit to stop
    /// whatever runs.
    #[arg(value_name = "TASK")]
    pub task: Option<String>,
}

impl StopCommand {
    pub fn execute(self, printer: &mut impl Printer, scope: Scope) -> Result<()> {
        self.execute_at(printer, scope, Timestamp::now())
    }

    /// Stops at `now`.
    pub fn execute_at(
        self,
        printer: &mut impl Printer,
        mut scope: Scope,
        now: Timestamp,
    ) -> Result<()> {
        let task = match &self.task {
            Some(query) => Some(scope.find(query)?.task.uid),
            None => None,
        };

        let collected = collect(&mut scope)?;
        let running: Vec<_> = collected
            .running()
            .into_iter()
            .filter(|found| task.as_ref().is_none_or(|uid| found.entry.task == *uid))
            .collect();

        if let Some(uid) = &task
            && running.is_empty()
        {
            bail!("Task `{uid}` does not run");
        }

        let mut stopped = Vec::with_capacity(running.len());
        for found in &running {
            let finished = stop(&mut scope, found, now)?;
            stopped.push(TimeEntryRow::new(&scope, &found.place, &finished, now));
        }

        sweep(&mut scope, &collected);
        printer.out(StopOutput { stopped })
    }
}

/// What `stop` did.
#[derive(Clone, Debug, Serialize, JsonSchema)]
#[serde(rename_all = "camelCase")]
pub struct StopOutput {
    /// The entries stopped.
    pub stopped: Vec<TimeEntryRow>,
}

impl fmt::Display for StopOutput {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        if self.stopped.is_empty() {
            return writeln!(f, "Nothing runs");
        }

        for entry in &self.stopped {
            let summary = text(&entry.summary);
            writeln!(f, "Stopped `{summary}` after {}", duration(entry.seconds))?;
        }

        Ok(())
    }
}

/// Show what runs, and since when.
///
/// A start no finished entry closes runs, wherever it was written: a
/// start another machine wrote and a sync brought included.
///
/// JSON output: `{"running": [...]}`, each a time entry.
#[derive(Debug, Parser)]
pub struct StatusCommand;

impl StatusCommand {
    pub fn execute(self, printer: &mut impl Printer, mut scope: Scope) -> Result<()> {
        let now = Timestamp::now();
        let running = collect(&mut scope)?
            .running()
            .iter()
            .map(|found| TimeEntryRow::new(&scope, &found.place, &found.entry, now))
            .collect();

        let errors = scope.unreached().to_vec();
        let partial = !errors.is_empty();
        print_listing(printer, StatusOutput { running, errors }, partial)
    }
}

/// What runs.
#[derive(Clone, Debug, Serialize, JsonSchema)]
#[serde(rename_all = "camelCase")]
pub struct StatusOutput {
    /// The running entries, one at most unless two machines started one
    /// each before a sync.
    pub running: Vec<TimeEntryRow>,
    /// The accounts the status could not reach, left out of it, one item
    /// error each (`kind` `unreached`).
    pub errors: Vec<Unreached>,
}

impl fmt::Display for StatusOutput {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        if self.running.is_empty() {
            writeln!(f, "Nothing runs")?;
        }

        for entry in &self.running {
            writeln!(
                f,
                "`{}` runs since {} ({})",
                text(&entry.summary),
                entry.local_start(),
                duration(entry.seconds)
            )?;
        }

        item_errors(&self.errors).write_after(f)
    }
}
