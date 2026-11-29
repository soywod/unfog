//! # Task delete
//!
//! The `task delete` command, removing the item holding one task.

use core::fmt;

use anyhow::Result;
use clap::Parser;
use pimalaya_cli::{printer::Printer, sanitize::text};
use schemars::JsonSchema;
use serde::Serialize;

use crate::{scope::Scope, shared::arg::TasklistFilterArg};

/// Delete a single task.
///
/// The item holding the task is removed, with no confirmation prompt
/// and no copy kept, gated on the version it was found at.
///
/// JSON output: `{"id"}`, the item deleted.
#[derive(Debug, Parser)]
pub struct TaskDeleteCommand {
    #[command(flatten)]
    pub tasklist: TasklistFilterArg,
    /// Task to delete: its handle, or a prefix of its UID.
    #[arg(value_name = "TASK")]
    pub task: String,
}

impl TaskDeleteCommand {
    pub fn execute(self, printer: &mut impl Printer, mut scope: Scope) -> Result<()> {
        let (found, item) = scope.locate(&self.task, self.tasklist.id.as_deref())?;
        let id = item.handle()?.to_owned();

        let client = scope.client(found.account);
        client.delete_item(&found.tasklist, &id, item.etag.as_deref())?;

        printer.out(TaskDeleteOutput {
            queued: client.queues_writes(),
            id,
        })
    }
}

/// The task the backend deleted.
#[derive(Clone, Debug, Serialize, JsonSchema)]
#[serde(rename_all = "camelCase")]
pub struct TaskDeleteOutput {
    /// Handle of the deleted item.
    pub id: String,
    /// Whether a sync engine applies the write later rather than now.
    pub queued: bool,
}

impl fmt::Display for TaskDeleteOutput {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self.queued {
            true => writeln!(
                f,
                "Task `{}` queued for deletion by the next sync",
                text(&self.id)
            ),
            false => writeln!(f, "Task `{}` successfully deleted", text(&self.id)),
        }
    }
}
