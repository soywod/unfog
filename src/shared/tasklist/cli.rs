//! # Tasklist command
//!
//! The `tasklist` command family, the portable view over the collections
//! an account holds tasks in.

use anyhow::Result;
use clap::Subcommand;
use pimalaya_cli::printer::Printer;

use crate::{
    capability,
    shared::{
        client::TaskClient,
        tasklist::{
            create::TasklistCreateCommand, delete::TasklistDeleteCommand,
            list::TasklistListCommand, update::TasklistUpdateCommand,
        },
    },
};

/// Unified API to manage the tasklists of the active account.
#[derive(Debug, Subcommand)]
pub enum TasklistCommand {
    #[command(visible_alias = "ls", after_long_help = capability::help("tasklist", "list"))]
    List(TasklistListCommand),
    #[command(after_long_help = capability::help("tasklist", "create"))]
    Create(TasklistCreateCommand),
    #[command(after_long_help = capability::help("tasklist", "update"))]
    Update(TasklistUpdateCommand),
    #[command(after_long_help = capability::help("tasklist", "delete"))]
    Delete(TasklistDeleteCommand),
}

impl TasklistCommand {
    pub fn execute(self, printer: &mut impl Printer, client: TaskClient) -> Result<()> {
        match self {
            Self::List(cmd) => cmd.execute(printer, client),
            Self::Create(cmd) => cmd.execute(printer, client),
            Self::Update(cmd) => cmd.execute(printer, client),
            Self::Delete(cmd) => cmd.execute(printer, client),
        }
    }
}
