//! # CLI
//!
//! The command tree unfog serves and its single dispatch point,
//! plus the configuration loading every command starts from.

use std::path::{Path, PathBuf};

use anyhow::Result;
use clap::{CommandFactory, Parser, Subcommand};
use pimalaya_cli::{
    clap::{
        args::{AccountFlag, ConfigFlags, JsonFlag, LogFlags},
        commands::{
            completion::CompletionCommand, json_schema::JsonSchemaCommand, manual::ManualCommand,
        },
    },
    error::with_code,
    long_version,
    printer::Printer,
    welcome::Welcome,
};
use pimalaya_config::toml::TomlConfig;

#[cfg(feature = "caldav")]
use crate::caldav::{cli::CaldavCommand, client::build_caldav_client};
#[cfg(feature = "pimdir")]
use crate::pimdir::{backend::PimdirBackend, cli::PimdirCommand};
#[cfg(feature = "vdir")]
use crate::vdir::{cli::VdirCommand, client::build_vdir_client};
use crate::{
    account::cli::AccountCommand,
    backend::{self, Backend},
    config::{AccountConfig, Config},
    error,
    gtd::cli::GtdCommand,
    import::ImportCommand,
    json_schema,
    mcp::McpCommand,
    repl::ReplCommand,
    scope::Scope,
    shared::{client::TaskClient, task::cli::TaskCommand, tasklist::cli::TasklistCommand},
    time::worktime::WorktimeCommand,
};

#[derive(Parser, Debug)]
#[command(name = env!("CARGO_PKG_NAME"))]
#[command(author, version, about)]
#[command(long_version = long_version!())]
#[command(propagate_version = true, infer_subcommands = true)]
pub struct UnfogCli {
    /// The command to run, a bare `unfog` showing this help.
    #[command(subcommand)]
    pub command: Option<UnfogCommand>,

    #[command(flatten)]
    pub config: ConfigFlags,
    #[command(flatten)]
    pub account: AccountFlag,
    /// Force a specific backend for the unified commands.
    ///
    /// Only the unified commands read it (`tasklist`, `task`, `gtd`,
    /// `worktime`, `import`, `account check`), the protocol-specific ones
    /// always using their own backend. `auto`, the default, picks the
    /// first configured backend in unfog's priority order (vdir, pimdir,
    /// caldav), a backend this build leaves out refused naming the cargo
    /// feature bringing it back rather than passed over. Any other value
    /// pins that one, and the command bails when the account carries no
    /// matching block.
    #[arg(short, long, global = true, default_value_t, value_parser = backend::parser())]
    pub backend: Backend,
    #[command(flatten)]
    pub json: JsonFlag,
    #[command(flatten)]
    pub log: LogFlags,
}

/// Every command unfog serves: the GTD family, the unified
/// cross-protocol API with the time reports, the protocol-specific
/// escape hatches, the sessions, then the meta commands.
#[derive(Debug, Subcommand)]
pub enum UnfogCommand {
    #[command(subcommand)]
    Gtd(GtdCommand),
    #[command(subcommand, alias = "tasklists")]
    Tasklist(TasklistCommand),
    #[command(subcommand, alias = "tasks")]
    Task(TaskCommand),
    #[command(alias = "wtime")]
    Worktime(WorktimeCommand),
    Import(ImportCommand),
    #[cfg(feature = "caldav")]
    #[command(subcommand)]
    Caldav(CaldavCommand),
    #[cfg(feature = "pimdir")]
    #[command(subcommand)]
    Pimdir(PimdirCommand),
    #[cfg(feature = "vdir")]
    #[command(subcommand)]
    Vdir(VdirCommand),
    Repl(ReplCommand),
    Mcp(McpCommand),
    #[command(subcommand)]
    Account(AccountCommand),
    #[command(alias = "completions")]
    Completion(CompletionCommand),
    #[command(alias = "manuals")]
    Manual(ManualCommand),
    #[command(alias = "json-schemas")]
    JsonSchema(JsonSchemaCommand),
}

/// The global config and the active account's, for a unified command.
///
/// The account `account_name` names, else the one marked default; a
/// missing configuration fails naming the path and the sample.
pub fn resolve_account(
    config_paths: &[PathBuf],
    account_name: Option<&str>,
) -> Result<(Config, AccountConfig)> {
    let mut config = load_config(config_paths)?;
    let (_, account_config) = config.take_account(account_name)?;
    Ok((config, account_config))
}

/// The sample configuration as a raw file, for `curl` to fetch.
const SAMPLE_RAW_URL: &str =
    "https://raw.githubusercontent.com/pimalaya/unfog/master/config.sample.toml";

/// The welcome a person meets when no configuration exists at `path`:
/// the commands creating it from `sample`, the shipped sample
/// configuration, or downloading it without one, then the Inbox.
pub fn welcome<'a>(
    path: &'a Path,
    config_paths: &'a [PathBuf],
    sample: Option<&'a Path>,
) -> Welcome<'a> {
    Welcome {
        bin: "unfog",
        intro: "Welcome to Unfog, the CLI to manage tasks.",
        path,
        config_paths,
        sample,
        sample_url: SAMPLE_RAW_URL,
        next: "Edit it and uncomment the options you need, then list your Inbox:",
        command: "gtd inbox",
    }
}

/// Loads the configuration from the merged `config_paths`.
///
/// A missing one fails with pimalaya-config's `ConfigMissingError`,
/// naming the path looked at and the sample configuration.
pub fn load_config(config_paths: &[PathBuf]) -> Result<Config> {
    Config::load(config_paths)
}

impl UnfogCommand {
    /// Runs the subcommand against the account `-a` names, or the
    /// default one.
    ///
    /// An account pimalaya-config could not take carries its code to the
    /// failure object (pimalaya-cli's `with_code`).
    pub fn execute(
        self,
        printer: &mut impl Printer,
        config_paths: &[PathBuf],
        account_name: Option<&str>,
        backend: Backend,
    ) -> Result<()> {
        self.run(printer, config_paths, account_name, backend)
            .map_err(|err| with_code(err, error::code))
    }

    /// Runs the subcommand, its failure as the backend gave it.
    fn run(
        self,
        printer: &mut impl Printer,
        config_paths: &[PathBuf],
        account_name: Option<&str>,
        backend: Backend,
    ) -> Result<()> {
        let scope = || Scope::resolve(config_paths, account_name, backend);

        match self {
            Self::Gtd(cmd) => cmd.execute(printer, config_paths, account_name, backend),
            Self::Tasklist(cmd) => {
                let client = TaskClient::resolve(config_paths, account_name, backend)?;
                cmd.execute(printer, client)
            }
            Self::Task(cmd) => cmd.execute(printer, config_paths, account_name, backend),
            Self::Worktime(cmd) => {
                let scope = scope()?;
                cmd.execute(printer, scope)
            }
            Self::Import(cmd) => {
                let client = TaskClient::resolve(config_paths, account_name, backend)?;
                cmd.execute(printer, client)
            }

            #[cfg(feature = "caldav")]
            Self::Caldav(cmd) => {
                let client = build_caldav_client(config_paths, account_name)?;
                cmd.execute(printer, client)
            }
            #[cfg(feature = "pimdir")]
            Self::Pimdir(cmd) => {
                let backend = PimdirBackend::build(config_paths, account_name)?;
                cmd.execute(printer, backend)
            }
            #[cfg(feature = "vdir")]
            Self::Vdir(cmd) => {
                let client = build_vdir_client(config_paths, account_name)?;
                cmd.execute(printer, client)
            }

            Self::Repl(cmd) => cmd.execute(printer, config_paths, account_name, backend),
            Self::Mcp(cmd) => cmd.execute(config_paths, account_name, backend),
            Self::Account(cmd) => cmd.execute(printer, config_paths, account_name, backend),
            Self::Completion(cmd) => cmd.execute(printer, UnfogCli::command()),
            Self::Manual(cmd) => cmd.execute(printer, UnfogCli::command()),
            Self::JsonSchema(cmd) => cmd.execute(printer, json_schema::registry()),
        }
    }
}
