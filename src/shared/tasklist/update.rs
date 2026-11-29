//! # Tasklist update
//!
//! The `tasklist update` command, patching a tasklist's mutable
//! properties.

use anyhow::Result;
use clap::Parser;
use pimalaya_cli::printer::Printer;

use crate::{
    capability::Capability,
    shared::{client::TaskClient, receipt::IdReceipt, tasklist::TasklistDiff},
};

/// Update a tasklist's name, description or colour.
///
/// Each flag updates only its own field and an omitted one is left
/// untouched. Pass an empty value to clear an optional field, as in
/// `--description ""`. A pimdir tasklist is refused coded `unsupported`:
/// its collections come from the sync engine filling the store.
///
/// JSON output: `{"id"}`, the tasklist updated.
#[derive(Debug, Parser)]
pub struct TasklistUpdateCommand {
    /// Tasklist to update, by its id.
    #[arg(value_name = "ID")]
    pub id: String,
    /// New display name.
    #[arg(short, long, value_name = "NAME")]
    pub name: Option<String>,
    /// New description. Pass an empty string to clear it.
    #[arg(short, long, value_name = "TEXT")]
    pub description: Option<String>,
    /// New hex colour (`#RRGGBB`). Pass an empty string to clear it.
    #[arg(long, value_name = "HEX")]
    pub color: Option<String>,
}

impl TasklistUpdateCommand {
    pub fn execute(self, printer: &mut impl Printer, mut client: TaskClient) -> Result<()> {
        let mut capabilities = Vec::new();
        if self.name.is_some() {
            capabilities.push(Capability::TasklistUpdate);
        }
        if self.description.is_some() {
            capabilities.push(Capability::TasklistDescription);
        }
        if self.color.is_some() {
            capabilities.push(Capability::TasklistColor);
        }
        client.require(&capabilities)?;

        let cleared = |value: String| (!value.is_empty()).then_some(value);
        let diff = TasklistDiff {
            name: self.name,
            description: self.description.map(cleared),
            color: self.color.map(cleared),
        };

        client.update_tasklist(&self.id, diff)?;

        printer.out(IdReceipt {
            id: self.id,
            done: "Tasklist updated",
        })
    }
}
