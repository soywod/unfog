//! # Account context
//!
//! The merged runtime account every command consumes: the global
//! [`Config`] with the selected `[accounts.<name>]` block folded on top.
//!
//! Defaults belong to the accessor methods rather than to the merge, so
//! an unset field stays distinguishable from a set one and the global
//! block keeps overriding nothing it did not name.

use anyhow::{Result, bail};
use pimalaya_cli::session::in_session;
use pimalaya_config::command::CommandConfig;

use crate::{
    config::{AccountConfig, Config},
    error::{ErrorCode, coded},
};

/// A configuration resolved for one run: every option a command reads,
/// each still unset until an accessor supplies its default.
#[derive(Debug, Default)]
pub struct Account {
    /// Fallback tasklist id for the `task` commands when their
    /// `-l/--tasklist` flag is omitted.
    pub tasklist_default: Option<String>,
    /// Command a task is edited through, spawned on the path of a
    /// temporary iCalendar file.
    pub task_composer: Option<CommandConfig>,
    /// Tasklist `capture` writes to.
    pub capture_tasklist: Option<String>,
    /// The calendar time entries are kept in.
    pub time_collection: Option<String>,
    /// The account holding `time_collection`, when not this one.
    pub time_account: Option<String>,
}

impl Account {
    /// Folds `other`'s set fields on top of `self`.
    pub fn merge(self, other: Self) -> Self {
        Self {
            tasklist_default: other.tasklist_default.or(self.tasklist_default),
            task_composer: other.task_composer.or(self.task_composer),
            capture_tasklist: other.capture_tasklist.or(self.capture_tasklist),
            time_collection: other.time_collection.or(self.time_collection),
            time_account: other.time_account.or(self.time_account),
        }
    }

    /// Resolves the tasklist id a `task` command operates on: the
    /// `-l/--tasklist` flag wins; otherwise the `tasklist.default`
    /// config is used; otherwise the command bails.
    pub fn tasklist_id(&self, flag: Option<String>) -> Result<String> {
        if let Some(id) = flag.or_else(|| self.tasklist_default.clone()) {
            return Ok(id);
        }

        Err(coded(
            ErrorCode::TasklistDefaultMissing,
            "Missing tasklist id; pass -l/--tasklist or set tasklist.default",
        ))
    }

    /// Resolves the composer a task is edited through.
    ///
    /// The flag wins, taken as a shell line, then the `task.composer`
    /// config, otherwise this bails naming both ways of setting one. Inside
    /// a session it is refused `stdin-taken`, the editor fighting the
    /// session for the terminal.
    pub fn task_composer(&self, flag: Option<String>) -> Result<CommandConfig> {
        if in_session() {
            let message = "Cannot run the composer (-i) inside a session; pass the iCalendar or \
                           the field flags instead";
            return Err(coded(ErrorCode::StdinTaken, message));
        }

        if let Some(line) = flag {
            return Ok(CommandConfig::Shell(line));
        }

        let Some(composer) = self.task_composer.clone() else {
            bail!(
                "No composer configured; set task.composer or pass --composer <COMMAND>, \
                 which is spawned on the path of the iCalendar to edit"
            )
        };

        Ok(composer)
    }
}

impl From<Config> for Account {
    fn from(config: Config) -> Self {
        Self {
            tasklist_default: config.tasklist.default,
            task_composer: config.task.composer,
            capture_tasklist: config.capture.tasklist,
            time_collection: config.time.collection,
            time_account: config.time.account,
        }
    }
}

impl From<AccountConfig> for Account {
    fn from(config: AccountConfig) -> Self {
        Self {
            tasklist_default: config.tasklist.default,
            task_composer: config.task.composer,
            capture_tasklist: config.capture.tasklist,
            time_collection: config.time.collection,
            time_account: config.time.account,
        }
    }
}
