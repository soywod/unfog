//! # Tasklist list
//!
//! The `tasklist list` command, printing the account's tasklists as
//! aligned columns.

use std::fmt;

use anyhow::Result;
use clap::Parser;
use pimalaya_cli::{columns::Columns, printer::Printer, sanitize::text};
use schemars::JsonSchema;
use serde::Serialize;

use crate::shared::{client::TaskClient, tasklist::Tasklist};

/// List the tasklists of the active account.
///
/// Every backend serves this the same way; use the protocol-specific listings
/// when you need what only one backend exposes.
///
/// JSON output: `{"tasklists": [{"id", "name", "description", "color",
/// "default"}]}`.
#[derive(Debug, Parser)]
pub struct TasklistListCommand;

impl TasklistListCommand {
    pub fn execute(self, printer: &mut impl Printer, mut client: TaskClient) -> Result<()> {
        let tasklists = client.list_tasklists()?;
        printer.out(TasklistListOutput { tasklists })
    }
}

/// The tasklist listing.
#[derive(Clone, Debug, Serialize, JsonSchema)]
#[serde(rename_all = "camelCase")]
pub struct TasklistListOutput {
    /// The tasklists of the account.
    pub tasklists: Vec<Tasklist>,
}

impl fmt::Display for TasklistListOutput {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}", tasklist_columns(&self.tasklists))
    }
}

/// The columns every tasklist listing prints: the id, the colour, the
/// default mark, the name, then the description, free text last.
pub fn tasklist_columns(tasklists: &[Tasklist]) -> Columns<'static> {
    let mut columns = Columns::new(["ID", "COLOR", "DEFAULT", "NAME", "DESCRIPTION"]);

    for tasklist in tasklists {
        columns.push([
            text(&tasklist.id).into_owned(),
            text(tasklist.color.as_deref().unwrap_or_default()).into_owned(),
            if tasklist.default { "default" } else { "" }.to_owned(),
            text(&tasklist.name).into_owned(),
            text(tasklist.description.as_deref().unwrap_or_default()).into_owned(),
        ]);
    }

    columns
}
