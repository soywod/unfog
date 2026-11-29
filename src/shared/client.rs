//! # Task client
//!
//! The cross-protocol dispatcher the unified commands run on.
//!
//! One variant per compiled-in backend, a value always holding exactly one,
//! picked from the account configuration by the `--backend` flag. Each method
//! dispatches to the active backend, whose glue lives in that protocol
//! module's backend submodule.
//!
//! The surface is the union of what the backends serve, each declaring
//! its level per capability (src/capability.rs): a verb a backend does
//! not serve is refused coded `capability-missing` before it connects.

#![cfg_attr(
    not(any(feature = "vdir", feature = "caldav", feature = "pimdir")),
    allow(unused_variables)
)]

use std::path::{Path, PathBuf};

#[cfg(not(any(feature = "vdir", feature = "caldav", feature = "pimdir")))]
use std::convert::Infallible;

use anyhow::{Result, bail};
use ical::component::IcalComponentKind;
use log::debug;

use crate::{
    account::context::Account,
    backend::Backend,
    capability::{self, Capability},
    cli::resolve_account,
    config::{AccountConfig, Config},
    error::{self, ErrorCode, coded},
    mcp::sending_closed,
    shared::{
        ical::invites,
        item::{ParkedAction, TaskItem, TaskItemQuery},
        task::Task,
        tasklist::{Tasklist, TasklistDiff},
    },
};

/// The active backend bundled with the merged runtime [`Account`].
///
/// The connection is opened on the first call that needs it and can be
/// dropped again with [`disconnect`](Self::disconnect). A command running
/// a composer holds none open while the editor is up: a server closes an
/// idle connection, and the write landing after a long edit would read
/// the end of a socket nobody is on the other end of any more.
pub struct TaskClient {
    /// What it takes to open the backend, kept so it can be reopened.
    config: BackendConfig,
    /// The open backend, `None` until something needs it.
    inner: Option<BackendClient>,
    /// The account the command runs against, config already merged.
    pub account: Account,
    /// The backends the account configures and this build serves, in
    /// the order `auto` tries them, which a refusal names.
    configured: Vec<&'static str>,
}

/// The backend a command runs against: the first block the account
/// configures that `backend` allows, in priority order (vdir, pimdir,
/// CalDAV), `None` when it configures none.
///
/// `auto` stops on the block of a backend this build leaves out, returned
/// as the error, rather than falls through to the next one: a
/// configuration reaches the same backend in every build, or fails
/// saying why.
pub fn resolve_backend(
    account_config: &AccountConfig,
    backend: Backend,
) -> Result<Option<Backend>, &'static str> {
    for (name, built) in account_config.blocks() {
        if !built {
            if backend == Backend::Auto {
                return Err(name);
            }

            continue;
        }

        let Ok(named) = name.parse::<Backend>() else {
            continue;
        };

        if backend == Backend::Auto || backend == named {
            return Ok(Some(named));
        }
    }

    Ok(None)
}

/// The configuration of the backend a [`TaskClient`] speaks to.
enum BackendConfig {
    #[cfg(feature = "vdir")]
    Vdir(crate::config::VdirConfig),
    #[cfg(feature = "caldav")]
    Caldav(Box<crate::config::CaldavConfig>),
    #[cfg(feature = "pimdir")]
    Pimdir(crate::config::PimdirConfig),
    /// Stands in when no backend is compiled in: never built, so every
    /// match over the backends stays exhaustive.
    #[cfg(not(any(feature = "vdir", feature = "caldav", feature = "pimdir")))]
    #[allow(dead_code)]
    Unused(Infallible),
}

/// Exactly one of the compiled-in per-backend glue clients.
enum BackendClient {
    #[cfg(feature = "vdir")]
    Vdir(crate::vdir::backend::VdirBackend),
    #[cfg(feature = "caldav")]
    Caldav(Box<crate::caldav::backend::CaldavBackend>),
    #[cfg(feature = "pimdir")]
    Pimdir(Box<crate::pimdir::backend::PimdirBackend>),
    /// Stands in when no backend is compiled in: never built, so every
    /// match over the backends stays exhaustive.
    #[cfg(not(any(feature = "vdir", feature = "caldav", feature = "pimdir")))]
    #[allow(dead_code)]
    Unused(Infallible),
}

impl TaskClient {
    /// Selects the backend from the account configuration.
    ///
    /// The first configured backend `backend` allows wins, in unfog's
    /// priority order: vdir, pimdir, CalDAV. That order prefers a local
    /// store to a network round-trip. Nothing is connected here: the
    /// first call that needs the network opens it.
    pub fn new(
        config: Config,
        #[allow(unused_mut)] mut account_config: AccountConfig,
        backend: Backend,
    ) -> Result<Self> {
        let configured = account_config.backends();
        let resolved = resolve_backend(&account_config, backend)
            .map_err(|name| error::backend_not_built(name, &configured))?;

        let selected = match resolved {
            #[cfg(feature = "vdir")]
            Some(Backend::Vdir) => account_config.vdir.take().map(BackendConfig::Vdir),
            #[cfg(feature = "pimdir")]
            Some(Backend::Pimdir) => account_config.pimdir.take().map(BackendConfig::Pimdir),
            #[cfg(feature = "caldav")]
            Some(Backend::Caldav) => account_config
                .caldav
                .take()
                .map(|config| BackendConfig::Caldav(Box::new(config))),
            _ => None,
        };

        let Some(config_) = selected else {
            bail!("No backend matching `{backend}` is configured for this account");
        };

        let account = Account::from(config).merge(Account::from(account_config));

        Ok(Self {
            config: config_,
            inner: None,
            account,
            configured,
        })
    }

    /// The name of the backend the client speaks to, as `--backend`
    /// spells it.
    pub fn backend_name(&self) -> &'static str {
        match &self.config {
            #[cfg(not(any(feature = "vdir", feature = "caldav", feature = "pimdir")))]
            BackendConfig::Unused(never) => match *never {},
            #[cfg(feature = "vdir")]
            BackendConfig::Vdir(_) => "vdir",
            #[cfg(feature = "caldav")]
            BackendConfig::Caldav(_) => "caldav",
            #[cfg(feature = "pimdir")]
            BackendConfig::Pimdir(_) => "pimdir",
        }
    }

    /// Fails with `capability-missing` on the first of `capabilities`
    /// the backend does not serve, before anything connects.
    pub fn require(&self, capabilities: &[Capability]) -> Result<()> {
        capability::require(self.backend_name(), &self.configured, capabilities)
    }

    /// Resolves the account a unified command runs against, and selects
    /// the backend serving it.
    pub fn resolve(
        config_paths: &[PathBuf],
        account_name: Option<&str>,
        backend: Backend,
    ) -> Result<Self> {
        let (config, account_config) = resolve_account(config_paths, account_name)?;

        Self::new(config, account_config, backend)
    }

    /// Drops the connection, so the next call opens a fresh one.
    ///
    /// Called before a composer runs: an editor session lasts minutes,
    /// and a server that closed the idle connection meanwhile would fail
    /// the write that comes after it.
    pub fn disconnect(&mut self) {
        if self.inner.take().is_some() {
            debug!("closing the backend connection");
        }
    }

    /// The open backend, opening it when it is not.
    fn open(&mut self) -> Result<&mut BackendClient> {
        if self.inner.is_none() {
            debug!("opening the backend connection");
            self.inner = Some(self.config.open()?);
        }

        Ok(self.inner.as_mut().expect("just opened"))
    }

    /// Lists every tasklist available to the active account.
    pub fn list_tasklists(&mut self) -> Result<Vec<Tasklist>> {
        match self.open()? {
            #[cfg(not(any(feature = "vdir", feature = "caldav", feature = "pimdir")))]
            BackendClient::Unused(never) => match *never {},
            #[cfg(feature = "vdir")]
            BackendClient::Vdir(client) => client.list_tasklists(),
            #[cfg(feature = "caldav")]
            BackendClient::Caldav(client) => client.list_tasklists(),
            #[cfg(feature = "pimdir")]
            BackendClient::Pimdir(client) => client.list_tasklists(),
        }
    }

    /// Creates a tasklist under `id`, with a name and optional decorations.
    ///
    /// Returns the identifier the backend actually assigned.
    ///
    /// A tasklist the account lists under `id` already is refused coded
    /// `tasklist-duplicate`, nothing written, whatever the backend: a
    /// server might take the create over it, or answer it alike.
    pub fn create_tasklist(
        &mut self,
        id: &str,
        name: &str,
        description: Option<&str>,
        color: Option<&str>,
    ) -> Result<String> {
        if self
            .list_tasklists()?
            .iter()
            .any(|tasklist| tasklist.id == id)
        {
            let message = format!("Cannot create tasklist `{id}`: it exists already");
            return Err(coded(ErrorCode::TasklistDuplicate, message));
        }

        match self.open()? {
            #[cfg(not(any(feature = "vdir", feature = "caldav", feature = "pimdir")))]
            BackendClient::Unused(never) => match *never {},
            #[cfg(feature = "vdir")]
            BackendClient::Vdir(client) => client.create_tasklist(id, name, description, color),
            #[cfg(feature = "caldav")]
            BackendClient::Caldav(client) => client.create_tasklist(id, name, description, color),
            #[cfg(feature = "pimdir")]
            BackendClient::Pimdir(client) => client.create_tasklist(id, name, description, color),
        }
    }

    /// Patches the tasklist `id` with `diff`.
    ///
    /// A tasklist the account does not list under `id` is refused coded
    /// `tasklist-not-found`, nothing written, whatever the backend.
    pub fn update_tasklist(&mut self, id: &str, diff: TasklistDiff) -> Result<()> {
        if !self
            .list_tasklists()?
            .iter()
            .any(|tasklist| tasklist.id == id)
        {
            let message = format!("Cannot update tasklist `{id}`: it does not exist");
            return Err(coded(ErrorCode::TasklistNotFound, message));
        }

        match self.open()? {
            #[cfg(not(any(feature = "vdir", feature = "caldav", feature = "pimdir")))]
            BackendClient::Unused(never) => match *never {},
            #[cfg(feature = "vdir")]
            BackendClient::Vdir(client) => client.update_tasklist(id, diff),
            #[cfg(feature = "caldav")]
            BackendClient::Caldav(client) => client.update_tasklist(id, diff),
            #[cfg(feature = "pimdir")]
            BackendClient::Pimdir(client) => client.update_tasklist(id, diff),
        }
    }

    /// Refuses, inside an MCP server without `--allow-send`, to `verb` an
    /// item whose `contents` or stored copy `item_id` names an attendee,
    /// whom the server or a sync may notify.
    ///
    /// The contents are checked first, so a refused document costs no
    /// read; the stored copy costs one.
    fn refuse_invitations(
        &mut self,
        verb: &str,
        tasklist_id: &str,
        item_id: Option<&str>,
        contents: Option<&[u8]>,
    ) -> Result<()> {
        if !sending_closed() {
            return Ok(());
        }

        let mut invited = contents.is_some_and(invites);

        if !invited && let Some(item_id) = item_id {
            invited = invites(&self.get_item(tasklist_id, item_id)?.contents);
        }

        if invited {
            let message = format!(
                "Cannot {verb} a task naming an attendee (ATTENDEE) without --allow-send: the \
                 server or a sync may notify them"
            );
            return Err(coded(ErrorCode::SendingClosed, message));
        }

        Ok(())
    }

    /// Refuses, inside an MCP server without `--allow-send`, to delete the
    /// tasklist `tasklist_id` while one of its items names an attendee or
    /// cannot be read to tell: deleting the tasklist deletes the item.
    fn refuse_held_invitations(&mut self, tasklist_id: &str) -> Result<()> {
        if !sending_closed() {
            return Ok(());
        }

        let listed = self.list_items(tasklist_id, TaskItemQuery::default())?;

        if listed.iter().any(|item| invites(&item.contents)) {
            let message = format!(
                "Cannot delete tasklist `{tasklist_id}` holding a task that names an attendee \
                 (ATTENDEE), or one that cannot be read to tell, without --allow-send: the \
                 server or a sync may notify them"
            );
            return Err(coded(ErrorCode::SendingClosed, message));
        }

        Ok(())
    }

    /// Deletes the tasklist `id` and every item it contains.
    pub fn delete_tasklist(&mut self, id: &str) -> Result<()> {
        self.refuse_held_invitations(id)?;
        match self.open()? {
            #[cfg(not(any(feature = "vdir", feature = "caldav", feature = "pimdir")))]
            BackendClient::Unused(never) => match *never {},
            #[cfg(feature = "vdir")]
            BackendClient::Vdir(client) => client.delete_tasklist(id),
            #[cfg(feature = "caldav")]
            BackendClient::Caldav(client) => client.delete_tasklist(id),
            #[cfg(feature = "pimdir")]
            BackendClient::Pimdir(client) => client.delete_tasklist(id),
        }
    }

    /// Lists the items of `tasklist_id`, narrowed by `query`.
    ///
    /// A backend SHALL narrow by kind before it paginates, so a page of
    /// tasks holds tasks.
    pub fn list_items(&mut self, tasklist_id: &str, query: TaskItemQuery) -> Result<Vec<TaskItem>> {
        match self.open()? {
            #[cfg(not(any(feature = "vdir", feature = "caldav", feature = "pimdir")))]
            BackendClient::Unused(never) => match *never {},
            #[cfg(feature = "vdir")]
            BackendClient::Vdir(client) => client.list_items(tasklist_id, query),
            #[cfg(feature = "caldav")]
            BackendClient::Caldav(client) => client.list_items(tasklist_id, query),
            #[cfg(feature = "pimdir")]
            BackendClient::Pimdir(client) => client.list_items(tasklist_id, query),
        }
    }

    /// The tasks of `tasklist_id` whose status and categories `keep`
    /// accepts, projected.
    ///
    /// CalDAV and vdir list the VTODOs and project them; pimdir decides
    /// from the task summaries the store keeps (`task_summary.status` and
    /// `categories`, the columns pimdir's guide queries), reading a body
    /// only for a task it keeps.
    pub fn select_tasks(
        &mut self,
        tasklist_id: &str,
        keep: &dyn Fn(Option<&str>, &[String]) -> bool,
    ) -> Result<Vec<Task>> {
        // NOTE: the one variant of a pimdir-only build.
        #[cfg(feature = "pimdir")]
        #[allow(irrefutable_let_patterns)]
        if let BackendClient::Pimdir(client) = self.open()? {
            return client.select_tasks(tasklist_id, keep);
        }

        let query = TaskItemQuery {
            kind: Some(IcalComponentKind::VTodo),
            ..Default::default()
        };

        Ok(self
            .list_items(tasklist_id, query)?
            .iter()
            .flat_map(Task::project)
            .filter(|task| keep(task.status.as_deref(), &task.categories))
            .collect())
    }

    /// Moves the item `item_id` of `from` to `to` within this account, as
    /// `contents`, in one write where the backend has one: on pimdir an
    /// `add` superseding the source (pimdir STORAGE §15), so the source is
    /// removed only once the add was pushed; on CalDAV a WebDAV `MOVE`.
    /// `None` where the backend has none, the caller then creating in the
    /// target and removing the source once the create was accepted.
    pub fn move_item(
        &mut self,
        from: &str,
        item_id: &str,
        to: &str,
        contents: Vec<u8>,
        if_match: Option<&str>,
    ) -> Result<Option<String>> {
        self.refuse_invitations("move", from, Some(item_id), Some(&contents))?;
        #[cfg(feature = "pimdir")]
        #[allow(irrefutable_let_patterns)]
        if let BackendClient::Pimdir(client) = self.open()? {
            return client
                .move_item(from, item_id, to, contents, if_match)
                .map(Some);
        }

        #[cfg(feature = "caldav")]
        #[allow(irrefutable_let_patterns)]
        if let BackendClient::Caldav(client) = self.open()? {
            return client.move_item(from, item_id, to, contents, if_match);
        }

        let _ = (from, item_id, to, contents, if_match);
        Ok(None)
    }

    /// Which of the `Message-ID`s `mids` a message the backend keeps
    /// replies to: on pimdir, a mail of the store whose `In-Reply-To`
    /// names it; no other backend keeps mail, so none.
    pub fn replied(&mut self, mids: &[String]) -> Result<Vec<String>> {
        if mids.is_empty() {
            return Ok(Vec::new());
        }

        #[cfg(feature = "pimdir")]
        #[allow(irrefutable_let_patterns)]
        if let BackendClient::Pimdir(client) = self.open()? {
            return client.replied(mids);
        }

        Ok(Vec::new())
    }

    /// The writes to this account's tasklists the store's owner parked:
    /// on pimdir, the parked queue rows of its calendars; no other
    /// backend queues writes, so none.
    pub fn parked(&mut self) -> Result<Vec<ParkedAction>> {
        #[cfg(feature = "pimdir")]
        #[allow(irrefutable_let_patterns)]
        if let BackendClient::Pimdir(client) = self.open()? {
            return client.parked();
        }

        Ok(Vec::new())
    }

    /// The root of the pimdir store this client reads, `None` on any
    /// other backend.
    pub fn pimdir_root(&self) -> Option<PathBuf> {
        match &self.config {
            #[cfg(feature = "pimdir")]
            BackendConfig::Pimdir(config) => Some(config.root.clone()),
            #[allow(unreachable_patterns)]
            _ => None,
        }
    }

    /// Whether this client and `other` read one pimdir store, the same
    /// root once both are resolved: an item of one can then be moved to
    /// the other by one superseding add.
    pub fn shares_store(&self, other: &TaskClient) -> bool {
        other
            .pimdir_root()
            .is_some_and(|root| self.reads_store(&root))
    }

    /// Whether this client reads the pimdir store at `root`, the roots
    /// compared resolved.
    pub fn reads_store(&self, root: &Path) -> bool {
        let Some(this) = self.pimdir_root() else {
            return false;
        };

        let resolve = |root: &Path| std::fs::canonicalize(root).unwrap_or(root.to_path_buf());
        resolve(&this) == resolve(root)
    }

    /// Moves into this account's `to` the item `item_id` of `from`, a
    /// collection another account of this same pimdir store reads, as one
    /// `add` superseding it (pimdir STORAGE §15), returning its link id.
    ///
    /// Refused on any backend but pimdir: see
    /// [`shares_store`](Self::shares_store).
    pub fn move_item_from_account(
        &mut self,
        from: &str,
        item_id: &str,
        to: &str,
        contents: Vec<u8>,
        if_match: Option<&str>,
    ) -> Result<String> {
        self.refuse_invitations("move", from, Some(item_id), Some(&contents))?;
        #[cfg(feature = "pimdir")]
        #[allow(irrefutable_let_patterns)]
        if let BackendClient::Pimdir(client) = self.open()? {
            return client.move_item_from_account(from, item_id, to, contents, if_match);
        }

        let _ = (from, item_id, to, contents, if_match);
        bail!("Only a pimdir store moves an item between two of its accounts")
    }

    /// Whether a write is queued for a sync to make rather than made: on
    /// pimdir it is staged in the store's queue, and may still be refused
    /// when the sync pushes it.
    pub fn queues_writes(&self) -> bool {
        self.pimdir_root().is_some()
    }

    /// Fetches the item `item_id` from `tasklist_id`.
    pub fn get_item(&mut self, tasklist_id: &str, item_id: &str) -> Result<TaskItem> {
        match self.open()? {
            #[cfg(not(any(feature = "vdir", feature = "caldav", feature = "pimdir")))]
            BackendClient::Unused(never) => match *never {},
            #[cfg(feature = "vdir")]
            BackendClient::Vdir(client) => client.get_item(tasklist_id, item_id),
            #[cfg(feature = "caldav")]
            BackendClient::Caldav(client) => client.get_item(tasklist_id, item_id),
            #[cfg(feature = "pimdir")]
            BackendClient::Pimdir(client) => client.get_item(tasklist_id, item_id),
        }
    }

    /// Stores raw iCalendar bytes as a new item, returning the id assigned.
    pub fn create_item(&mut self, tasklist_id: &str, contents: Vec<u8>) -> Result<String> {
        self.refuse_invitations("create", tasklist_id, None, Some(&contents))?;
        match self.open()? {
            #[cfg(not(any(feature = "vdir", feature = "caldav", feature = "pimdir")))]
            BackendClient::Unused(never) => match *never {},
            #[cfg(feature = "vdir")]
            BackendClient::Vdir(client) => client.create_item(tasklist_id, contents),
            #[cfg(feature = "caldav")]
            BackendClient::Caldav(client) => client.create_item(tasklist_id, contents),
            #[cfg(feature = "pimdir")]
            BackendClient::Pimdir(client) => client.create_item(tasklist_id, contents),
        }
    }

    /// Replaces the contents of `item_id` inside `tasklist_id`.
    ///
    /// `if_match` is the entity tag to gate the write on, `None` overwriting
    /// unconditionally.
    pub fn update_item(
        &mut self,
        tasklist_id: &str,
        item_id: &str,
        contents: Vec<u8>,
        if_match: Option<&str>,
    ) -> Result<()> {
        self.refuse_invitations("update", tasklist_id, Some(item_id), Some(&contents))?;
        match self.open()? {
            #[cfg(not(any(feature = "vdir", feature = "caldav", feature = "pimdir")))]
            BackendClient::Unused(never) => match *never {},
            #[cfg(feature = "vdir")]
            BackendClient::Vdir(client) => {
                client.update_item(tasklist_id, item_id, contents, if_match)
            }
            #[cfg(feature = "caldav")]
            BackendClient::Caldav(client) => {
                client.update_item(tasklist_id, item_id, contents, if_match)
            }
            #[cfg(feature = "pimdir")]
            BackendClient::Pimdir(client) => {
                client.update_item(tasklist_id, item_id, contents, if_match)
            }
        }
    }

    /// Deletes `item_id` from `tasklist_id`, gated on `if_match` as
    /// [`update_item`](Self::update_item) is.
    pub fn delete_item(
        &mut self,
        tasklist_id: &str,
        item_id: &str,
        if_match: Option<&str>,
    ) -> Result<()> {
        self.refuse_invitations("delete", tasklist_id, Some(item_id), None)?;
        match self.open()? {
            #[cfg(not(any(feature = "vdir", feature = "caldav", feature = "pimdir")))]
            BackendClient::Unused(never) => match *never {},
            #[cfg(feature = "vdir")]
            BackendClient::Vdir(client) => client.delete_item(tasklist_id, item_id, if_match),
            #[cfg(feature = "caldav")]
            BackendClient::Caldav(client) => client.delete_item(tasklist_id, item_id, if_match),
            #[cfg(feature = "pimdir")]
            BackendClient::Pimdir(client) => client.delete_item(tasklist_id, item_id, if_match),
        }
    }
}

impl BackendConfig {
    /// Opens the backend this configuration describes.
    fn open(&self) -> Result<BackendClient> {
        match self {
            #[cfg(not(any(feature = "vdir", feature = "caldav", feature = "pimdir")))]
            Self::Unused(never) => match *never {},
            #[cfg(feature = "vdir")]
            Self::Vdir(config) => {
                use crate::vdir::backend::VdirBackend;
                Ok(BackendClient::Vdir(VdirBackend::new(config.clone())))
            }
            #[cfg(feature = "pimdir")]
            Self::Pimdir(config) => {
                use crate::pimdir::backend::PimdirBackend;
                let client = PimdirBackend::new(config.clone())?;
                Ok(BackendClient::Pimdir(Box::new(client)))
            }
            #[cfg(feature = "caldav")]
            Self::Caldav(config) => {
                use crate::caldav::backend::CaldavBackend;
                let client = CaldavBackend::new(config.as_ref().clone())?;
                Ok(BackendClient::Caldav(Box::new(client)))
            }
        }
    }
}

/// 1-indexed pagination over an in-memory list.
///
/// `page_size = None` returns the whole slice, while a size of zero or a page
/// past the end returns nothing.
#[cfg(any(feature = "vdir", feature = "caldav", test))]
pub fn paginate<T>(items: Vec<T>, page: Option<u32>, page_size: Option<u32>) -> Vec<T> {
    let Some(size) = page_size else {
        return items;
    };

    if size == 0 {
        return Vec::new();
    }

    let page = page.unwrap_or(1).max(1);
    let skip = ((page - 1) as usize).saturating_mul(size as usize);

    if skip >= items.len() {
        return Vec::new();
    }

    items.into_iter().skip(skip).take(size as usize).collect()
}

#[cfg(test)]
mod tests {
    use crate::shared::client::paginate;

    #[test]
    fn pagination_windows_the_list_and_clamps_past_the_end() {
        let items = || vec![1, 2, 3, 4, 5];

        assert_eq!(paginate(items(), None, None), vec![1, 2, 3, 4, 5]);
        assert_eq!(paginate(items(), Some(1), Some(2)), vec![1, 2]);
        assert_eq!(paginate(items(), Some(3), Some(2)), vec![5]);
        assert!(paginate(items(), Some(9), Some(2)).is_empty());
        assert!(paginate(items(), None, Some(0)).is_empty());

        // NOTE: a page of zero is clamped to the first page rather than
        // underflowing the skip.
        assert_eq!(paginate(items(), Some(0), Some(2)), vec![1, 2]);
    }
}
