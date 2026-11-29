//! # Views
//!
//! `inbox`, `next`, `waiting` and `someday`: the open tasks of every
//! account and tasklist of the scope, sorted as `task list` sorts them.

use std::fmt;

use anyhow::Result;
use clap::Parser;
use jiff::{Timestamp, civil::DateTime, tz::TimeZone};
use pimalaya_cli::{
    columns::Columns,
    error::{ItemErrors, PartialOutcome},
    printer::Printer,
    sanitize::text,
};
use schemars::JsonSchema;
use serde::Serialize;

use crate::{
    scope::{Located, Scope, Unreached},
    shared::task::{
        Task,
        find::short_id,
        gtd::{GtdState, GtdView},
    },
};

/// List the Inbox: what was captured and is not clarified yet.
///
/// The open tasks carrying the `inbox` category, compared
/// case-insensitively, across every account and tasklist.
///
/// JSON output: `{"view", "tasks": [{"shortId", "account", "tasklist",
/// "id", "uid", "summary", ...}]}`.
#[derive(Debug, Parser)]
pub struct InboxCommand;

/// List the next actions.
///
/// The open tasks carrying none of `inbox`, `waiting` and `someday`
/// (a task with no status included), across every account and tasklist.
/// `--category` narrows to the tasks carrying it: a context, a project.
///
/// JSON output: as `inbox`.
#[derive(Debug, Parser)]
pub struct NextCommand {
    /// Only list the tasks carrying this category, the flag repeating:
    /// a task has to carry every one named.
    #[arg(long = "category", short = 'C', value_name = "TEXT")]
    pub categories: Vec<String>,
}

/// List what someone else owes: the open tasks carrying `waiting`.
///
/// JSON output: as `inbox`.
#[derive(Debug, Parser)]
pub struct WaitingCommand;

/// List what is not a commitment: the open tasks carrying `someday`.
///
/// JSON output: as `inbox`.
#[derive(Debug, Parser)]
pub struct SomedayCommand;

impl InboxCommand {
    pub fn execute(self, printer: &mut impl Printer, mut scope: Scope) -> Result<()> {
        let output = view(&mut scope, GtdView::Inbox, &[])?;
        let errors = !output.errors.is_empty();
        print_listing(printer, output, errors)
    }
}

impl NextCommand {
    pub fn execute(self, printer: &mut impl Printer, mut scope: Scope) -> Result<()> {
        let output = view(&mut scope, GtdView::Next, &self.categories)?;
        let errors = !output.errors.is_empty();
        print_listing(printer, output, errors)
    }
}

impl WaitingCommand {
    pub fn execute(self, printer: &mut impl Printer, mut scope: Scope) -> Result<()> {
        let output = view(&mut scope, GtdView::Waiting, &[])?;
        let errors = !output.errors.is_empty();
        print_listing(printer, output, errors)
    }
}

impl SomedayCommand {
    pub fn execute(self, printer: &mut impl Printer, mut scope: Scope) -> Result<()> {
        let output = view(&mut scope, GtdView::Someday, &[])?;
        let errors = !output.errors.is_empty();
        print_listing(printer, output, errors)
    }
}

/// The tasks of one view across the scope, sorted, with their short ids.
pub fn view(scope: &mut Scope, view: GtdView, filter: &[String]) -> Result<GtdViewOutput> {
    view_at(scope, view, filter, Timestamp::now())
}

/// The view at `now`, the instant a waiting task's age is counted to.
pub fn view_at(
    scope: &mut Scope,
    view: GtdView,
    filter: &[String],
    now: Timestamp,
) -> Result<GtdViewOutput> {
    // NOTE: the query first, so a filter it cannot spell is refused
    // before anything is listed.
    let query = view.query(filter)?;
    let found = scope.select(&|status, categories| view.holds(status, categories, filter))?;
    let len = scope.short_len()?;
    Ok(GtdViewOutput::new(scope, view, query, found, len, now))
}

/// How many whole days `task` has waited at `now`, since its `DTSTAMP`.
pub fn waited_days(task: &Task, now: Timestamp) -> Option<i64> {
    let stamp = task.stamp.as_deref()?.trim();
    let civil = DateTime::strptime("%Y%m%dT%H%M%S", stamp.strip_suffix(['Z', 'z'])?).ok()?;
    let since = civil.to_zoned_datetime(TimeZone::UTC).ok()?.timestamp();

    Some((now.as_second() - since.as_second()).max(0) / 86_400)
}

/// What Next orders a task by: due ones first by date, then by priority
/// (1 first, none last), then the oldest captured.
fn next_key(task: &Task) -> (bool, Option<String>, i64, (bool, String)) {
    let due = task.due_key();
    let priority = task
        .priority
        .filter(|priority| (1..=9).contains(priority))
        .unwrap_or(10);

    (due.is_none(), due, priority, task.captured_key())
}

/// One task of a view, with where it lives.
#[derive(Clone, Debug, Serialize, JsonSchema)]
#[serde(rename_all = "camelCase")]
pub struct GtdViewRow {
    /// The shortest `UID` prefix telling apart every task of the scope,
    /// which `gtd clarify` and the `task` commands take.
    pub short_id: String,
    /// The account holding the task.
    pub account: String,
    /// The tasklist holding the task.
    pub tasklist: String,
    /// How many whole days a waiting task has waited, since it was last
    /// written (its `DTSTAMP`): the Waiting view alone tells it.
    pub waited_days: Option<i64>,
    /// The task.
    #[serde(flatten)]
    pub task: Task,
}

/// A view of the scope.
#[derive(Clone, Debug, Serialize, JsonSchema)]
#[serde(rename_all = "camelCase")]
pub struct GtdViewOutput {
    #[serde(skip)]
    multi: bool,
    /// The view listed.
    pub view: GtdView,
    /// The view as pimdir conventions/gtd.md §1 spells it, for a search
    /// over a pimdir store to ask the same.
    pub query: String,
    /// The tasks: for Next, due ones first by date, then by priority,
    /// then the oldest captured; for the others, the oldest captured
    /// first.
    pub tasks: Vec<GtdViewRow>,
    /// The accounts the listing could not reach, left out of it, one item
    /// error each (`kind` `unreached`).
    pub errors: Vec<Unreached>,
}

impl GtdViewOutput {
    /// Sorts the tasks of a view and gives them their short ids, `len`
    /// long: counted over the whole scope, so every verb accepts them.
    pub fn new(
        scope: &Scope,
        view: GtdView,
        query: String,
        mut found: Vec<Located>,
        len: usize,
        now: Timestamp,
    ) -> Self {
        match view {
            GtdView::Next => found.sort_by_cached_key(|found| next_key(&found.task)),
            _ => found.sort_by_cached_key(|found| found.task.captured_key()),
        }

        Self {
            multi: scope.is_multi(),
            view,
            query,
            tasks: found
                .into_iter()
                .map(|found| GtdViewRow {
                    short_id: short_id(&found.task.uid, len),
                    account: scope.name(found.account).to_owned(),
                    tasklist: found.tasklist,
                    waited_days: match view {
                        GtdView::Waiting => waited_days(&found.task, now),
                        _ => None,
                    },
                    task: found.task,
                })
                .collect(),
            errors: scope.unreached().to_vec(),
        }
    }
}

impl GtdViewOutput {
    /// The tasks of the view as columns, its item errors aside.
    pub fn columns(&self) -> Columns<'static> {
        let mut header = vec!["ID", "DUE", "PRIORITY", "TASKLIST"];

        if self.multi {
            header.push("ACCOUNT");
        }

        if self.view == GtdView::Waiting {
            header.push("WAITED");
            header.push("CONTACT");
        }

        header.push("CATEGORIES");
        header.push("SUMMARY");

        let mut columns = Columns::new(header);

        for row in &self.tasks {
            let task = &row.task;

            // NOTE: the view already says the state, so the column shows
            // the person's own categories.
            let categories: Vec<&str> = task
                .categories
                .iter()
                .map(String::as_str)
                .filter(|category| GtdState::of(category).is_none())
                .collect();

            let priority = task
                .priority
                .filter(|priority| *priority > 0)
                .map(|priority| priority.to_string())
                .unwrap_or_default();

            let mut cells = vec![
                row.short_id.clone(),
                task.due.clone().unwrap_or_default(),
                priority,
                text(&row.tasklist).into_owned(),
            ];

            if self.multi {
                cells.push(text(&row.account).into_owned());
            }

            if self.view == GtdView::Waiting {
                let waited = row.waited_days.map(|days| format!("{days}d"));
                cells.push(waited.unwrap_or_default());
                cells.push(text(&task.contacts.join(",")).into_owned());
            }

            cells.push(text(&categories.join(",")).into_owned());
            cells.push(text(&task.table_summary()).into_owned());
            columns.push(cells);
        }

        columns
    }
}

impl fmt::Display for GtdViewOutput {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}", self.columns())?;
        item_errors(&self.errors).write_after(f)
    }
}

/// The item errors of `errors`, as a text output prints them last.
pub fn item_errors(errors: &[Unreached]) -> ItemErrors {
    let mut lines = ItemErrors::default();

    for error in errors {
        lines.push(&error.error);
    }

    lines
}

/// Prints `output`, then ends with the partial-outcome status when the
/// listing left `errors` out.
pub fn print_listing<T>(printer: &mut impl Printer, output: T, errors: bool) -> Result<()>
where
    T: fmt::Display + Serialize,
{
    printer.out(output)?;

    match errors {
        true => Err(PartialOutcome::default().into()),
        false => Ok(()),
    }
}
