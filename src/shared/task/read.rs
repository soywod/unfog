//! # Task read
//!
//! The `task read` command, printing one task's fields or the exact
//! bytes the backend stores.

use std::fmt;

use anyhow::{Result, bail};
use clap::Parser;
use pimalaya_cli::{
    printer::Printer,
    sanitize::{lines, text},
};
use schemars::JsonSchema;
use serde::Serialize;

use crate::{
    scope::Scope,
    shared::{arg::TasklistFilterArg, item::ItemContents, task::Task},
};

/// Read a single task.
///
/// Prints the task's fields, or with `--raw` the iCalendar exactly as
/// the backend stores it.
///
/// JSON output: `{"task": {...}, "contents", "encoding"}`, the projection
/// and the stored iCalendar: its text, `encoding` `utf-8`, or its base64,
/// `encoding` `base64`, for bytes that are not valid UTF-8.
#[derive(Debug, Parser)]
pub struct TaskReadCommand {
    #[command(flatten)]
    pub tasklist: TasklistFilterArg,
    /// Print the stored iCalendar bytes instead of the fields.
    #[arg(long)]
    pub raw: bool,
    /// Task to read: its handle, or a prefix of its UID.
    #[arg(value_name = "TASK")]
    pub task: String,
}

impl TaskReadCommand {
    pub fn execute(self, printer: &mut impl Printer, mut scope: Scope) -> Result<()> {
        let (_, item) = scope.locate(&self.task, self.tasklist.id.as_deref())?;

        let Some(task) = Task::project(&item).into_iter().next() else {
            bail!("Task `{}` holds no VTODO", self.task);
        };

        let contents = ItemContents::of(&item.contents);

        printer.out(TaskReadOutput {
            raw: self.raw,
            task,
            contents,
        })
    }
}

/// The read task: its projection and its stored bytes.
#[derive(Clone, Debug, Serialize, JsonSchema)]
#[serde(rename_all = "camelCase")]
pub struct TaskReadOutput {
    #[serde(skip)]
    raw: bool,
    /// The task's fields.
    pub task: Task,
    /// The stored iCalendar bytes, as text or base64.
    #[serde(flatten)]
    pub contents: ItemContents,
}

impl fmt::Display for TaskReadOutput {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        if self.raw {
            return writeln!(f, "{}", lines(self.contents.contents.trim_end()));
        }

        let task = &self.task;
        let mut line = |label: &str, value: Option<&str>| match value {
            Some(value) if !value.is_empty() => writeln!(f, "{label:<12}{}", text(value)),
            _ => Ok(()),
        };

        line(
            "Id",
            Some(
                task.id
                    .as_deref()
                    .unwrap_or("none, queued for the next sync"),
            ),
        )?;
        line("UID", Some(&task.uid))?;
        line("Summary", Some(&task.summary))?;
        line("Status", task.status.as_deref())?;
        line("Progress", Some(&task.progress()))?;
        line("Start", task.start.as_deref())?;
        line("Due", task.due.as_deref())?;
        line("Completed", task.completed.as_deref())?;
        line("Priority", task.priority.map(|p| p.to_string()).as_deref())?;
        line("Categories", Some(&task.categories.join(", ")))?;
        line("Parent", task.parent.as_deref())?;
        line("URL", task.url.as_deref())?;
        line("Alarms", Some(&task.alarms.join(", ")))?;

        if let Some(description) = &task.description {
            writeln!(f)?;
            writeln!(f, "{}", lines(description.trim_end()))?;
        }

        Ok(())
    }
}
