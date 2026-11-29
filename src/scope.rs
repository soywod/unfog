//! # Scope
//!
//! The accounts a GTD view or a time command spans: every configured
//! account, or the one `-a/--account` names, each through the backend
//! `--backend` selects for it.
//!
//! The views are global (pimdir conventions/gtd.md §1): a task captured in one
//! account and clarified into another shows in the same Next. A task is
//! found across the whole scope by its handle or a prefix of its `UID`,
//! as within one tasklist.

use std::path::PathBuf;

use anyhow::{Result, anyhow, bail};
use ical::component::IcalComponentKind;
use log::debug;
use pimalaya_cli::error::{ItemError, code_of};
use pimalaya_config::toml::TomlConfig;
use schemars::JsonSchema;
use serde::Serialize;

use crate::{
    backend::Backend,
    cli::load_config,
    config::Config,
    error::{
        ErrorCode::{self, BackendNotBuilt, TaskAmbiguous, TaskNotFound},
        coded,
    },
    shared::{
        client::TaskClient,
        item::{TaskItem, TaskItemQuery},
        task::{
            Task,
            find::{short_len, undashed},
        },
    },
};

/// The accounts a command spans, each with its backend client.
pub struct Scope {
    /// The accounts, the default one first, then by name, then the
    /// extra ones [`open`](Self::open) added.
    pub accounts: Vec<ScopeAccount>,
    /// The configuration the accounts were opened from.
    config: Config,
    /// The backend each account is opened through.
    backend: Backend,
    /// The listing of every task, once taken.
    snapshot: Option<Vec<Located>>,
    /// The accounts that listing could not reach.
    unreached: Vec<Unreached>,
}

/// An account a listing could not reach, as the item error of a listing
/// spanning several reports it: `{id, code, error, sources, kind, account}`,
/// `id` `null` and `kind` `unreached` (pimalaya-cli output.md, Shared nouns
/// keep one shape).
#[derive(Clone, Debug, Serialize, JsonSchema)]
#[serde(rename_all = "camelCase")]
pub struct Unreached {
    /// The failure that left the account out.
    #[serde(flatten)]
    pub error: ItemError<ErrorCode>,
    /// What failed: `unreached`, an account the listing could not reach.
    pub kind: UnreachedKind,
    /// The account's name.
    pub account: String,
}

/// The kind of an [`Unreached`] item error.
#[derive(Clone, Copy, Debug, Serialize, JsonSchema)]
#[serde(rename_all = "kebab-case")]
pub enum UnreachedKind {
    /// An account the listing could not reach.
    Unreached,
}

/// One account of a [`Scope`].
pub struct ScopeAccount {
    /// The account's name in the configuration.
    pub name: String,
    /// The client of the backend selected for it.
    pub client: TaskClient,
    /// Whether it was opened for its calendar alone (`time.account`),
    /// outside the accounts the command spans: its tasks are not listed.
    pub extra: bool,
}

/// A task found in a scope, with where it lives.
#[derive(Clone, Debug)]
pub struct Located {
    /// The index of its account in [`Scope::accounts`].
    pub account: usize,
    /// The tasklist holding it.
    pub tasklist: String,
    /// The task.
    pub task: Task,
}

impl Scope {
    /// Loads the configuration and opens every account `account_name`
    /// lets in: that one alone when given, else every account.
    ///
    /// An account carrying no backend `backend` allows is left out, unless
    /// it is the one named; one whose backend this build leaves out is kept
    /// as an item error, `backend-not-built`, a listing printing it with
    /// what it read elsewhere; a scope left with no account is refused, by
    /// that refusal when one was.
    pub fn resolve(
        config_paths: &[PathBuf],
        account_name: Option<&str>,
        backend: Backend,
    ) -> Result<Self> {
        let config = load_config(config_paths)?;
        Self::new(config, account_name, backend)
    }

    /// Opens the accounts of `config` `account_name` lets in.
    pub fn new(config: Config, account_name: Option<&str>, backend: Backend) -> Result<Self> {
        let mut names: Vec<(bool, String)> = match account_name {
            Some(name) => vec![(true, name.to_owned())],
            None => config
                .accounts
                .iter()
                .map(|(name, account)| (!account.default, name.clone()))
                .collect(),
        };
        names.sort();

        let mut accounts = Vec::with_capacity(names.len());
        let mut left_out = Vec::new();
        let mut not_built = None;
        let all = config.clone();

        for (_, name) in names {
            let mut config = config.clone();

            let (name, account_config) = config.take_account(Some(&name))?;

            config.accounts.clear();

            match TaskClient::new(config, account_config, backend) {
                Ok(client) => accounts.push(ScopeAccount {
                    name,
                    client,
                    extra: false,
                }),
                Err(err) if account_name.is_none() && code_of(&err) == Some(BackendNotBuilt) => {
                    debug!("leaving account `{name}` out, its backend is not built: {err}");
                    left_out.push(Unreached {
                        error: ItemError::new(None, &err),
                        kind: UnreachedKind::Unreached,
                        account: name,
                    });
                    not_built.get_or_insert(err);
                }
                Err(err) if account_name.is_none() => {
                    debug!("leaving account `{name}` out: {err}");
                }
                Err(err) => return Err(err),
            }
        }

        if accounts.is_empty() {
            if let Some(err) = not_built {
                return Err(err);
            }

            bail!("No account configured with a backend matching `{backend}`");
        }

        Ok(Self {
            accounts,
            config: all,
            backend,
            snapshot: None,
            unreached: left_out,
        })
    }

    /// Whether the scope spans more than one account, which a listing
    /// then names.
    pub fn is_multi(&self) -> bool {
        self.accounts
            .iter()
            .filter(|account| !account.extra)
            .count()
            > 1
    }

    /// The index of the account named `name`, opening it as an extra
    /// account when the scope does not span it: the account a
    /// `time.account` names, say, while `-a` narrows the scope.
    pub fn open(&mut self, name: &str) -> Result<usize> {
        if let Some(index) = self
            .accounts
            .iter()
            .position(|account| account.name == name)
        {
            return Ok(index);
        }

        let mut config = self.config.clone();
        let (name, account_config) = config.take_account(Some(name))?;
        config.accounts.clear();

        let client = TaskClient::new(config, account_config, self.backend)?;
        self.accounts.push(ScopeAccount {
            name,
            client,
            extra: true,
        });

        Ok(self.accounts.len() - 1)
    }

    /// The name of the account at `index`.
    pub fn name(&self, index: usize) -> &str {
        &self.accounts[index].name
    }

    /// The client of the account at `index`.
    pub fn client(&mut self, index: usize) -> &mut TaskClient {
        &mut self.accounts[index].client
    }

    /// Whether the accounts at `a` and `b` read one pimdir store.
    pub fn share_store(&self, a: usize, b: usize) -> bool {
        self.accounts[a]
            .client
            .shares_store(&self.accounts[b].client)
    }

    /// The index of the account named `name`.
    pub fn index_of(&self, name: &str) -> Result<usize> {
        match self
            .accounts
            .iter()
            .position(|account| account.name == name)
        {
            Some(index) => Ok(index),
            None => bail!("Account `{name}` is not configured, or carries no matching backend"),
        }
    }

    /// Every task of every tasklist of the scope whose status and
    /// categories `keep` accepts, from the scope's one listing.
    pub fn select(
        &mut self,
        keep: &dyn Fn(Option<&str>, &[String]) -> bool,
    ) -> Result<Vec<Located>> {
        Ok(self
            .snapshot()?
            .iter()
            .filter(|found| keep(found.task.status.as_deref(), &found.task.categories))
            .cloned()
            .collect())
    }

    /// Every task of the scope.
    pub fn tasks(&mut self) -> Result<Vec<Located>> {
        Ok(self.snapshot()?.to_vec())
    }

    /// Every task of every tasklist of every account the scope spans,
    /// listed once per command and kept: the views, the short ids and the
    /// lookups of one command all read the same listing.
    ///
    /// An account that cannot be listed while the scope spans several is
    /// left out and kept in [`unreached`](Self::unreached), an item error:
    /// one dead server never hides the others. Alone, it fails.
    pub fn snapshot(&mut self) -> Result<&[Located]> {
        if self.snapshot.is_none() {
            let spanned = self.accounts.iter().filter(|a| !a.extra).count();
            let mut found = Vec::new();
            let mut unreached = Vec::new();

            for (index, account) in self.accounts.iter_mut().enumerate() {
                if account.extra {
                    continue;
                }

                match list(index, &mut account.client) {
                    Ok(tasks) => found.extend(tasks),
                    Err(err) if spanned > 1 => {
                        debug!(
                            "leaving account `{}` out, it cannot be listed: {err:#}",
                            account.name
                        );
                        unreached.push(Unreached {
                            error: ItemError::new(None, &err),
                            kind: UnreachedKind::Unreached,
                            account: account.name.clone(),
                        });
                    }
                    Err(err) => return Err(err),
                }
            }

            self.unreached.extend(unreached);
            self.snapshot = Some(found);
        }

        Ok(self.snapshot.as_deref().unwrap_or_default())
    }

    /// The accounts the last listing could not reach.
    pub fn unreached(&self) -> &[Unreached] {
        &self.unreached
    }

    /// The length of the short ids telling apart every `UID` of the
    /// scope, so a short id a view prints works with every verb.
    pub fn short_len(&mut self) -> Result<usize> {
        let tasks = self.snapshot()?;
        Ok(short_len(tasks.iter().map(|found| found.task.uid.as_str())))
    }

    /// Finds the task `query` names across the scope: by the handle of its
    /// item, else by a prefix of its `UID`, dashes ignored.
    ///
    /// A prefix matching several tasks is refused naming them, never
    /// guessed.
    pub fn find(&mut self, query: &str) -> Result<Located> {
        self.find_in(query, None)
    }

    /// Finds the task `query` names across the scope, in the tasklist
    /// `tasklist` alone when given (`-l`).
    ///
    /// A task not found while an account was unreached is refused naming
    /// it: it may be there.
    pub fn find_in(&mut self, query: &str, tasklist: Option<&str>) -> Result<Located> {
        let query = query.trim();

        if query.is_empty() {
            bail!("Cannot find a task from an empty id");
        }

        let tasks: Vec<Located> = self
            .tasks()?
            .into_iter()
            .filter(|found| tasklist.is_none_or(|id| found.tasklist == id))
            .collect();

        let by_handle: Vec<&Located> = tasks
            .iter()
            .filter(|found| found.task.id.as_deref() == Some(query))
            .collect();

        if let [found] = by_handle.as_slice() {
            return Ok((*found).clone());
        }

        let prefix = undashed(query);
        let mut matching: Vec<&Located> = match by_handle.is_empty() {
            true => tasks
                .iter()
                .filter(|found| undashed(&found.task.uid).starts_with(&prefix))
                .collect(),
            false => by_handle,
        };

        // NOTE: an item may hold several VTODOs sharing one UID (a
        // recurring task and its overrides), which are one task; two queued
        // creates, both without an id, are told apart by their UID.
        matching.dedup_by(|a, b| {
            a.account == b.account
                && a.tasklist == b.tasklist
                && a.task.id == b.task.id
                && a.task.uid == b.task.uid
        });

        match matching.as_slice() {
            [] if !self.unreached.is_empty() => {
                let names: Vec<&str> = self
                    .unreached
                    .iter()
                    .map(|unreached| unreached.account.as_str())
                    .collect();
                let message = format!(
                    "Cannot find task `{query}` in the accounts reached; {} could not be \
                     listed and may hold it",
                    names.join(", ")
                );
                Err(coded(TaskNotFound, message))
            }
            [] => Err(coded(TaskNotFound, format!("Cannot find task `{query}`"))),
            [found] => Ok((*found).clone()),
            several => {
                let names: Vec<String> = several
                    .iter()
                    .map(|found| {
                        format!(
                            "{} ({}/{})",
                            found.task.uid,
                            self.name(found.account),
                            found.tasklist
                        )
                    })
                    .collect();
                let message = format!(
                    "Task id `{query}` is ambiguous, it names {}; give more of it",
                    names.join(", ")
                );
                Err(coded(TaskAmbiguous, message))
            }
        }
    }

    /// Finds the task `query` names, in the tasklist `tasklist` alone
    /// when given, and reads the item holding it afresh: what a verb
    /// writing one task starts from.
    pub fn locate(&mut self, query: &str, tasklist: Option<&str>) -> Result<(Located, TaskItem)> {
        let found = self.find_in(query, tasklist)?;
        let item = self.item(&found)?;
        Ok((found, item))
    }

    /// The item holding a located task, read afresh so its entity tag
    /// guards the write that follows.
    ///
    /// A pimdir create queued for the next sync has no id to read it by:
    /// it is taken from the tasklist's listing, and carries no id, which
    /// [`TaskItem::handle`] refuses to write to.
    pub fn item(&mut self, found: &Located) -> Result<TaskItem> {
        let client = self.client(found.account);

        if let Some(id) = &found.task.id {
            return client.get_item(&found.tasklist, id);
        }

        let query = TaskItemQuery {
            kind: Some(IcalComponentKind::VTodo),
            ..Default::default()
        };

        client
            .list_items(&found.tasklist, query)?
            .into_iter()
            .find(|item| {
                item.id.is_none()
                    && Task::project(item)
                        .iter()
                        .any(|task| task.uid == found.task.uid)
            })
            .ok_or_else(|| anyhow!("Cannot find task `{}` any more", found.task.uid))
    }
}

/// Every task of every tasklist of the account at `index`.
fn list(index: usize, client: &mut TaskClient) -> Result<Vec<Located>> {
    let mut found = Vec::new();

    for tasklist in client.list_tasklists()? {
        let tasks = client.select_tasks(&tasklist.id, &|_, _| true)?;

        found.extend(tasks.into_iter().map(|task| Located {
            account: index,
            tasklist: tasklist.id.clone(),
            task,
        }));
    }

    Ok(found)
}
