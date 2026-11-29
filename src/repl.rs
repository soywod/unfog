//! # Repl command
//!
//! The `repl` subcommand, a session over stdin and stdout running the
//! CLI's own commands against one account and one `--backend`.
//!
//! pimalaya-cli's [`Repl`] runs the loop: each line split as a shell splits
//! it, parsed with the one-shot grammar plus `--json` and run with the
//! session's flags, every answer on stdout, the session flags and a nested
//! `repl` or `mcp` refused by name, and `--version` printing the version
//! the command tree carries. It claims stdin, so a command that would read
//! its own input there is refused `stdin-taken`
//! (`pimalaya_cli::session::check_stdin`), and so are the composer and the
//! interactive clarification, which would fight the session for the
//! terminal.
//!
//! Each line builds its scope afresh: a listing reads what the backends
//! hold now, never what an earlier line listed.

use std::path::PathBuf;

use anyhow::Result;
use clap::Parser;
use pimalaya_cli::{printer::Printer, repl::Repl};

use crate::{
    backend::Backend,
    cli::{UnfogCommand, resolve_account},
    error::ErrorCode,
};

/// Start a session running commands over one account.
///
/// Each line is a command without the binary name (`gtd inbox`, `task
/// done 4c1e`); the account and `--backend` are the session's, and
/// `--json` on a line switches that line alone to JSON. A command reading
/// stdin, the composer (`-i`) and the interactive `gtd clarify` are
/// refused. `quit`, `exit`, or EOF ends it.
#[derive(Debug, Parser)]
pub struct ReplCommand;

impl ReplCommand {
    /// Runs the read-eval-print loop until EOF or a quit command, each
    /// line printing as `printer` does unless it asks for JSON.
    pub fn execute(
        self,
        printer: &impl Printer,
        config_paths: &[PathBuf],
        account_name: Option<&str>,
        backend: Backend,
    ) -> Result<()> {
        // NOTE: resolved once up front, so a missing configuration or
        // account fails the session rather than its first command.
        resolve_account(config_paths, account_name)?;

        let mut repl = Repl::new("unfog", printer.is_json());
        repl.fixed.extend(["-b", "--backend"]);

        repl.run::<UnfogCommand, ErrorCode>(|printer, cmd| {
            cmd.execute(printer, config_paths, account_name, backend)
        })
    }
}
