//! # Task command
//!
//! The `task` command family, the VTODO view over a tasklist, and the
//! time tracked on a task.

use std::path::PathBuf;

use anyhow::Result;
use clap::Subcommand;
use pimalaya_cli::printer::Printer;

use crate::{
    backend::Backend,
    capability,
    scope::Scope,
    shared::{
        client::TaskClient,
        task::{
            create::TaskCreateCommand,
            delete::TaskDeleteCommand,
            done::{TaskDoneCommand, TaskUndoneCommand},
            list::TaskListCommand,
            read::TaskReadCommand,
            update::TaskUpdateCommand,
        },
    },
    time::track::{StartCommand, StatusCommand, StopCommand},
};

/// Unified API to manage tasks.
///
/// Every subcommand taking a task takes the handle of the item holding
/// it, or a prefix of its UID, dashes ignored, and finds it across every
/// configured account and tasklist, `-a` narrowing to one account and
/// `-l` to one tasklist. `start`, `stop` and `status` span every account
/// too; `list` and `add` work on one tasklist of one account.
#[derive(Debug, Subcommand)]
pub enum TaskCommand {
    #[command(visible_alias = "ls", after_long_help = capability::help("task", "list"))]
    List(TaskListCommand),
    #[command(after_long_help = capability::help("task", "read"))]
    Read(TaskReadCommand),
    #[command(alias = "create", after_long_help = capability::help("task", "add"))]
    Add(TaskCreateCommand),
    #[command(after_long_help = capability::help("task", "update"))]
    Update(TaskUpdateCommand),
    #[command(after_long_help = capability::help("task", "done"))]
    Done(TaskDoneCommand),
    #[command(after_long_help = capability::help("task", "undone"))]
    Undone(TaskUndoneCommand),
    #[command(after_long_help = capability::help("task", "delete"))]
    Delete(TaskDeleteCommand),
    #[command(after_long_help = capability::help("task", "start"))]
    Start(StartCommand),
    #[command(after_long_help = capability::help("task", "stop"))]
    Stop(StopCommand),
    Status(StatusCommand),
}

impl TaskCommand {
    pub fn execute(
        self,
        printer: &mut impl Printer,
        config_paths: &[PathBuf],
        account_name: Option<&str>,
        backend: Backend,
    ) -> Result<()> {
        // NOTE: a listing and an add name their tasklist on one
        // account; every other verb finds its task across the scope.
        let cmd = match self {
            Self::List(cmd) => {
                let client = TaskClient::resolve(config_paths, account_name, backend)?;
                return cmd.execute(printer, client);
            }
            Self::Add(cmd) => {
                let client = TaskClient::resolve(config_paths, account_name, backend)?;
                return cmd.execute(printer, client);
            }
            cmd => cmd,
        };

        let scope = Scope::resolve(config_paths, account_name, backend)?;

        match cmd {
            Self::Read(cmd) => cmd.execute(printer, scope),
            Self::Update(cmd) => cmd.execute(printer, scope),
            Self::Done(cmd) => cmd.execute(printer, scope),
            Self::Undone(cmd) => cmd.execute(printer, scope),
            Self::Delete(cmd) => cmd.execute(printer, scope),
            Self::Start(cmd) => cmd.execute(printer, scope),
            Self::Stop(cmd) => cmd.execute(printer, scope),
            Self::Status(cmd) => cmd.execute(printer, scope),
            Self::List(_) | Self::Add(_) => unreachable!("handled above"),
        }
    }
}
