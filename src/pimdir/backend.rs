//! # Pimdir backend
//!
//! The shared-API adapter over a pimdir store, projecting its items
//! through [`io_pimdir`]'s reader plus the blob store.
//!
//! An item whose body is not local still lists, carrying no bytes; only
//! a read of it reports "body not fetched", the cue to sync rather than
//! a data-loss error. Its kind answers from the typed summary the store
//! keeps beside the row (pimdir STORAGE Annex A).
//!
//! Writes append one action to the store's queue (pimdir STORAGE
//! §15.1): one producer gates it with the body in hand, then writes the
//! body and the row pinning it under its staging lock (§8), so a
//! refused write leaves nothing behind. The owner, a sync, derives the
//! summary from that body, applies and pushes it, while the reader folds
//! the pending queue over its reads so a staged change shows before
//! that.
//!
//! Collections come from the sync, so the collection verbs (create,
//! delete) are not served here: a cache does not invent collections its
//! source does not have.
//!
//! Ids are the store's public `seq`, stable across every collection an
//! item is filed in, never the internal link id.

use std::{ops::ControlFlow, path::PathBuf};

use anyhow::{Result, anyhow};
use ical::component::IcalComponentKind;
use io_pimdir::{
    capability::{CALENDAR_SCHEDULING, PimdirPartial},
    client::{
        PimdirError, TIME_COLLECTION,
        producer::PimdirProducer,
        reader::{PimdirCollection, PimdirItem},
    },
    codec::{PimdirAction, PimdirSupersedes},
    collection::PimdirCollectionId,
    object::PimdirHash,
    placement::PimdirFlags,
    summary::{
        PimdirSummary,
        calendar::{PimdirTaskSummary, derive},
    },
};
use log::warn;
use pimalaya_cli::error::CodedError;
use pimalaya_config::toml::TomlConfig;

use crate::{
    cli::load_config,
    config::PimdirConfig,
    error::{self, ErrorCode, coded},
    pimdir::{
        client::PimdirClient,
        status::{PimdirCalendarStatus, PimdirRefusedStatus, PimdirStatusOutput},
    },
    shared::{
        ical::holds_kind,
        item::{ParkedAction, TaskItem, TaskItemQuery},
        task::Task,
        tasklist::{Tasklist, TasklistDiff},
    },
};

/// The media type a pimdir collection carries to be a calendar.
pub(crate) const CALENDAR_KIND: &str = "text/calendar";

/// How many items to pull per keyset page when scanning a collection.
#[cfg(not(test))]
const SCAN_BATCH: usize = 500;

/// A batch small enough for a test store to span several.
#[cfg(test)]
const SCAN_BATCH: usize = 7;

/// The shared-API glue over a pimdir store.
pub struct PimdirBackend {
    pub(crate) client: PimdirClient,
    /// The account the backend reads for, as the configuration names it,
    /// empty when built from a bare store configuration.
    pub name: String,
}

impl PimdirBackend {
    /// Opens the store at the configured root.
    pub fn new(config: PimdirConfig) -> Result<Self> {
        Ok(Self {
            client: PimdirClient::new(config)?,
            name: String::new(),
        })
    }

    /// Loads the configuration, picks the active account, then opens
    /// the store.
    ///
    /// Bails when the account carries no `[pimdir]` block.
    pub fn build(config_paths: &[PathBuf], account_name: Option<&str>) -> Result<Self> {
        let mut config = load_config(config_paths)?;
        let (name, mut account_config) = config.take_account(account_name)?;

        let pimdir_config = account_config
            .pimdir
            .take()
            .ok_or_else(|| anyhow!("pimdir configuration is missing for account `{name}`"))?;

        let mut backend = Self::new(pimdir_config)?;
        backend.name = name;
        Ok(backend)
    }

    /// Lists the calendar collections that take tasks.
    ///
    /// Those declaring `text/calendar`, plus the kind-less ones a sync
    /// created before any consumer declared a kind, but a calendar a
    /// source states refuses VTODO (`calendar.component.vtodo` `none`, pimdir STORAGE
    /// §15.6), which stays reachable as a `time.collection`.
    pub fn list_tasklists(&mut self) -> Result<Vec<Tasklist>> {
        let mut collections = Vec::new();
        for collection in self.calendar_collections()? {
            if self
                .client
                .reader
                .accepts_vtodo(&collection.id)
                .map_err(error::pimdir)?
            {
                collections.push(collection);
            }
        }

        let mut tasklists: Vec<Tasklist> = collections
            .into_iter()
            .map(|collection| Tasklist {
                name: if collection.name.is_empty() {
                    collection.id.clone()
                } else {
                    collection.name
                },
                id: collection.id,
                description: collection.description,
                color: collection.color,
                default: collection.role.as_deref() == Some("default"),
            })
            .collect();

        tasklists.sort_by(|a, b| a.name.cmp(&b.name));
        Ok(tasklists)
    }

    /// Refuses to create a tasklist.
    ///
    /// Declaring a collection is an owner write (pimdir STORAGE §8) and
    /// this backend is a producer, and a collection no sync knows about
    /// is one no sync would carry.
    pub fn create_tasklist(
        &mut self,
        _id: &str,
        _name: &str,
        _description: Option<&str>,
        _color: Option<&str>,
    ) -> Result<String> {
        Err(unsupported("create"))
    }

    /// Refuses to update a tasklist, for the same reason as
    /// [`create_tasklist`](Self::create_tasklist).
    pub fn update_tasklist(&mut self, _id: &str, _diff: TasklistDiff) -> Result<()> {
        Err(unsupported("update"))
    }

    /// Refuses to delete a tasklist, for the same reason as
    /// [`create_tasklist`](Self::create_tasklist).
    pub fn delete_tasklist(&mut self, _id: &str) -> Result<()> {
        Err(unsupported("delete"))
    }

    /// Lists a collection's items, reading each local body.
    ///
    /// An unhydrated item lists with empty contents, its kind answered
    /// from the stored summary. The collection streams through in keyset
    /// batches, one body held at a time, and the scan stops once the
    /// page is full. A body is read only to answer the kind or to be
    /// returned, never for an item the stored summary already rules out.
    pub fn list_items(&mut self, tasklist_id: &str, query: TaskItemQuery) -> Result<Vec<TaskItem>> {
        self.known_collection(tasklist_id)?;

        let mut page = Window::new(query.page, query.page_size);
        if page.is_closed() {
            return Ok(Vec::new());
        }

        let restaged = match query.kind {
            Some(_) => self.restaged()?,
            None => Vec::new(),
        };
        let leaving = self.superseded(tasklist_id)?;

        self.scan(tasklist_id, |stored| {
            if leaving.contains(&stored.seq) || ruled_out(&stored, query.kind, &restaged) {
                return Ok(ControlFlow::Continue(()));
            }

            // NOTE: with no kind to answer, an item before the page needs
            // no body to be counted.
            if query.kind.is_none() && page.skips() {
                return Ok(ControlFlow::Continue(()));
            }

            let item = self.item_from(tasklist_id, &stored)?;

            if let Some(kind) = query.kind {
                if !is_kind(&item, &stored, kind) {
                    return Ok(ControlFlow::Continue(()));
                }

                if page.skips() {
                    return Ok(ControlFlow::Continue(()));
                }
            }

            Ok(page.keep(item))
        })?;

        for item in self.pending(tasklist_id)? {
            if page.is_full() {
                break;
            }

            if query
                .kind
                .is_some_and(|kind| !holds_kind(&item.contents, kind))
                || page.skips()
            {
                continue;
            }

            let _ = page.keep(item);
        }

        Ok(page.into_items())
    }

    /// The tasks of a collection whose status and categories `keep`
    /// accepts, decided from the task summaries the store keeps.
    ///
    /// `task_summary.status` and `task_summary.categories` are the
    /// columns pimdir's convention reads its views from (conventions/gtd.md
    /// §1), so a task `keep` refuses is passed over unread. A task it keeps is
    /// projected from its body, or from its summary while the body is not
    /// local; one a pending `update` repoints, or that carries no summary
    /// yet, is decided from its body instead, the summary describing the
    /// old one.
    pub fn select_tasks(
        &mut self,
        tasklist_id: &str,
        keep: &dyn Fn(Option<&str>, &[String]) -> bool,
    ) -> Result<Vec<Task>> {
        self.known_collection(tasklist_id)?;

        let restaged = self.restaged()?;
        let leaving = self.superseded(tasklist_id)?;
        let mut tasks = Vec::new();

        self.scan(tasklist_id, |stored| {
            if leaving.contains(&stored.seq) {
                return Ok(ControlFlow::Continue(()));
            }

            let summary = match &stored.summary {
                _ if restaged.contains(&stored.seq) => None,
                Some(PimdirSummary::Task(summary)) => Some(summary),
                Some(_) if stored.object.is_some() => return Ok(ControlFlow::Continue(())),
                _ => None,
            };

            if let Some(summary) = summary
                && !keep(summary.status.as_deref(), &summary.categories)
            {
                return Ok(ControlFlow::Continue(()));
            }

            let item = self.item_from(tasklist_id, &stored)?;

            if item.contents.is_empty() {
                if let Some(summary) = summary {
                    tasks.push(task_from_summary(stored.seq, summary));
                }
                return Ok(ControlFlow::Continue(()));
            }

            tasks.extend(
                Task::project(&item)
                    .into_iter()
                    .filter(|task| keep(task.status.as_deref(), &task.categories)),
            );

            Ok(ControlFlow::Continue(()))
        })?;

        for item in self.pending(tasklist_id)? {
            tasks.extend(
                Task::project(&item)
                    .into_iter()
                    .filter(|task| keep(task.status.as_deref(), &task.categories)),
            );
        }

        Ok(tasks)
    }

    /// Which of the `Message-ID`s `mids` a mail of the store replies to.
    pub fn replied(&mut self, mids: &[String]) -> Result<Vec<String>> {
        self.client.reader.replied(mids).map_err(error::pimdir)
    }

    /// Reads one item's bytes from its content-addressed blob.
    ///
    /// Fails with a clear "body not fetched" when the item is not
    /// hydrated: a state to resolve with a sync, not a missing item.
    pub fn get_item(&mut self, tasklist_id: &str, item_id: &str) -> Result<TaskItem> {
        self.known_collection(tasklist_id)?;

        let stored = self.item(tasklist_id, item_id)?;

        let Some(hash) = stored.object else {
            return Err(CodedError::new(
                ErrorCode::BodyPending,
                format!(
                    "Item `{item_id}` in tasklist `{tasklist_id}` is not downloaded yet \
                     (body not fetched); run a sync to hydrate it"
                ),
            )
            .into());
        };

        let contents = self.client.blobs.get(&hash)?.ok_or_else(|| {
            anyhow!("Body blob missing for item `{item_id}` in tasklist `{tasklist_id}`")
        })?;

        Ok(TaskItem {
            id: Some(stored.seq.to_string()),
            tasklist_id: tasklist_id.to_owned(),
            etag: Some(hash.0),
            contents,
        })
    }

    /// Stages a locally-authored item as an `add` the next sync pushes.
    ///
    /// Returns the item's link id, its `UID` under the store's own
    /// derivation (pimdir STORAGE Annex A.4): a queued create carries no
    /// public `seq` until the store's owner applies it, so there is no
    /// store-assigned id to report yet.
    pub fn create_item(&mut self, tasklist_id: &str, contents: Vec<u8>) -> Result<String> {
        self.add(tasklist_id, contents, None)
    }

    /// Stages a move of the item `item_id` of `from` into `to` as one
    /// `add` carrying `supersedes` it (pimdir STORAGE §15): the store
    /// tombstones the source as it applies the add, and pushes that
    /// tombstone only once the add was pushed, so a parked add or a
    /// refused push leaves the task where it was.
    ///
    /// `if_match` gates the staging on the source's version, as
    /// [`update_item`](Self::update_item) does.
    pub fn move_item(
        &mut self,
        from: &str,
        item_id: &str,
        to: &str,
        contents: Vec<u8>,
        if_match: Option<&str>,
    ) -> Result<String> {
        self.known_collection(from)?;
        self.move_item_from_account(from, item_id, to, contents, if_match)
    }

    /// Stages a move into `to` of the item `item_id` of `from`, a
    /// collection of another account of this same store, as
    /// [`move_item`](Self::move_item) does within one account.
    ///
    /// Collection ids are store-wide (pimdir STORAGE §9.2), so the add this
    /// account stages may supersede an item another account reads; `from`
    /// is the source account's to vouch for, having listed the item.
    pub fn move_item_from_account(
        &mut self,
        from: &str,
        item_id: &str,
        to: &str,
        contents: Vec<u8>,
        if_match: Option<&str>,
    ) -> Result<String> {
        let stored = self.item(from, item_id)?;
        check_version(&stored, from, item_id, if_match)?;

        let supersedes = PimdirSupersedes {
            collection: PimdirCollectionId(from.to_owned()),
            seq: stored.seq,
        };

        self.add(to, contents, Some(supersedes))
    }

    /// Stages an `add` of `contents` into `tasklist_id`, returning its
    /// link id.
    fn add(
        &mut self,
        tasklist_id: &str,
        contents: Vec<u8>,
        supersedes: Option<PimdirSupersedes>,
    ) -> Result<String> {
        self.known_collection(tasklist_id)?;

        let link_id = derive(&contents).link_id;

        self.stage(tasklist_id, &contents, |hash| PimdirAction::Add {
            link_id: Some(link_id.clone()),
            flags: PimdirFlags::default(),
            object: Some(hash),
            supersedes,
        })?;

        Ok(link_id.0)
    }

    /// Stages a body replacement as an `update` the next sync pushes.
    ///
    /// `if_match` gates the staging on the item's version, the store's
    /// hash of its body with the pending queue folded in, and the update
    /// states that version as the body it replaces (pimdir STORAGE
    /// §15.3): the store's owner parks it if a sync replaced that body
    /// before the queue drained, rather than overwrite a change the edit
    /// never saw. With no `if_match` no body was read, and the update
    /// applies over whatever the item holds. The engine still three-way
    /// merges the update against the base body it recorded at sync time:
    /// the gate is the caller's, the merge the store's.
    pub fn update_item(
        &mut self,
        tasklist_id: &str,
        item_id: &str,
        contents: Vec<u8>,
        if_match: Option<&str>,
    ) -> Result<()> {
        self.known_collection(tasklist_id)?;

        let stored = self.item(tasklist_id, item_id)?;
        let read = check_version(&stored, tasklist_id, item_id, if_match)?;

        let seq = stored.seq;
        self.stage(tasklist_id, &contents, |object| PimdirAction::Update {
            seq,
            object,
            if_match: read,
            resolves: None,
        })?;

        Ok(())
    }

    /// Stages a `remove` action: a tombstone, then a server-side delete.
    ///
    /// `if_match` gates it as it gates [`update_item`](Self::update_item).
    pub fn delete_item(
        &mut self,
        tasklist_id: &str,
        item_id: &str,
        if_match: Option<&str>,
    ) -> Result<()> {
        self.known_collection(tasklist_id)?;

        let stored = self.item(tasklist_id, item_id)?;
        let read = check_version(&stored, tasklist_id, item_id, if_match)?;
        let action = PimdirAction::Remove {
            seq: stored.seq,
            if_match: read,
            resolves: None,
        };
        enqueue(&mut self.client.producer()?, tasklist_id, &action)
    }

    /// Collects the accounts, the per-calendar hydration state and the
    /// parked writes that `pimdir status` reports.
    pub fn status(&mut self) -> Result<PimdirStatusOutput> {
        let accounts = self.client.reader.list_accounts().map_err(error::pimdir)?;
        let parked = self.parked()?;
        let mut calendars = Vec::new();
        let mut refused = Vec::new();

        for collection in self.calendar_collections()? {
            let (mut total, mut hydrated) = (0, 0);
            self.scan(&collection.id, |item| {
                total += 1;
                hydrated += usize::from(item.object.is_some());
                Ok(ControlFlow::Continue(()))
            })?;
            let refusals = self
                .client
                .reader
                .refusals(&collection.id)
                .map_err(error::pimdir)?;
            refused.extend(refusals.into_iter().map(|row| PimdirRefusedStatus {
                collection: collection.id.clone(),
                item_id: row.seq.to_string(),
                source: row.source,
                reason: row.reason,
                refused_at: row.refused_at,
            }));

            let queued = self
                .client
                .reader
                .count_pending_creates(&collection.id)
                .map_err(error::pimdir)?;
            let parked_here = parked
                .iter()
                .filter(|parked| parked.collection == collection.id)
                .count();

            calendars.push(PimdirCalendarStatus {
                name: if collection.name.is_empty() {
                    collection.id.clone()
                } else {
                    collection.name
                },
                id: collection.id,
                total,
                hydrated,
                queued,
                parked: parked_here,
            });
        }

        calendars.sort_by(|a, b| a.name.cmp(&b.name));

        Ok(PimdirStatusOutput {
            account: self.client.account.clone(),
            accounts,
            calendars,
            parked,
            refused,
        })
    }

    /// The writes to this account's calendars the store's owner parked
    /// (pimdir STORAGE §15.2), in queue order.
    pub fn parked(&self) -> Result<Vec<ParkedAction>> {
        let identity = self.store_identity()?;
        let ids: Vec<String> = self
            .calendar_collections()?
            .into_iter()
            .map(|collection| collection.id)
            .collect();

        Ok(self
            .client
            .reader
            .parked_actions()
            .map_err(error::pimdir)?
            .into_iter()
            .filter(|parked| ids.contains(&parked.collection))
            .map(|parked| ParkedAction {
                row: parked.id,
                handle: crate::pimdir::queue::handle(&identity, parked.id),
                collection: parked.collection,
                kind: parked.action,
                error: parked.error,
            })
            .collect())
    }

    /// The store's calendar collections.
    ///
    /// Narrowed to the configured account when the store groups several
    /// (pimdir STORAGE §9.2), and without the local time collection another
    /// consumer of pimdir conventions/gtd.md §2 may keep, which holds time
    /// entries, never tasks.
    pub(crate) fn calendar_collections(&self) -> Result<Vec<PimdirCollection>> {
        let collections = match self.client.account.as_deref() {
            Some(account) => self
                .client
                .reader
                .list_collections_by_account(Some(account)),
            None => self.client.reader.list_collections(),
        }
        .map_err(error::pimdir)?;

        Ok(collections
            .into_iter()
            .filter(|collection| collection.kind.is_empty() || collection.kind == CALENDAR_KIND)
            .filter(|collection| collection.id != TIME_COLLECTION)
            .collect())
    }

    /// Fails unless `tasklist_id` names a calendar the store knows.
    ///
    /// The read seam answers an unknown collection with an empty page
    /// and the queue takes any name, so a typo in `-l` would read as an
    /// empty calendar and stage into one nothing ever applies.
    pub(crate) fn known_collection(&self, tasklist_id: &str) -> Result<()> {
        let mut ids: Vec<String> = self
            .calendar_collections()?
            .into_iter()
            .map(|collection| collection.id)
            .collect();

        if ids.iter().any(|id| id == tasklist_id) {
            return Ok(());
        }

        ids.sort();

        let message = format!(
            "Tasklist `{tasklist_id}` not found; this account holds: {}",
            ids.join(", "),
        );
        Err(coded(ErrorCode::TasklistNotFound, message))
    }

    /// Walks every live item of a collection by keyset paging, each
    /// with its summary joined, until `visit` breaks.
    ///
    /// In the order the store maintains for calendars, start ascending.
    /// One batch of rows is held at a time, never the collection.
    fn scan(
        &self,
        tasklist_id: &str,
        mut visit: impl FnMut(PimdirItem) -> Result<ControlFlow<()>>,
    ) -> Result<()> {
        let mut cursor: Option<(String, i64)> = None;

        loop {
            let batch = self
                .client
                .reader
                .list_summaries(
                    tasklist_id,
                    cursor.as_ref().map(|(key, seq)| (key.as_str(), *seq)),
                    SCAN_BATCH,
                )
                .map_err(error::pimdir)?;
            let count = batch.len();

            if let Some(last) = batch.last() {
                cursor = Some((last.sort_key.clone(), last.seq));
            }

            for item in batch {
                if visit(item)?.is_break() {
                    return Ok(());
                }
            }

            if count < SCAN_BATCH {
                return Ok(());
            }
        }
    }

    /// The public ids of the items a pending `update` repoints, store
    /// wide.
    ///
    /// The reader folds the new body in, while the summary beside the
    /// row is still the one the owner derived from the old body, so it
    /// cannot rule such an item out.
    fn restaged(&self) -> Result<Vec<i64>> {
        Ok(self
            .client
            .reader
            .list_pending_actions()
            .map_err(error::pimdir)?
            .into_iter()
            .filter_map(|pending| match pending.action {
                PimdirAction::Update { seq, .. } => Some(seq),
                _ => None,
            })
            .collect())
    }

    /// The public ids of the items of `tasklist_id` a pending `add`
    /// supersedes: items being moved, listed where they go rather than
    /// twice.
    fn superseded(&self, tasklist_id: &str) -> Result<Vec<i64>> {
        Ok(self
            .client
            .reader
            .list_pending_actions()
            .map_err(error::pimdir)?
            .into_iter()
            .filter_map(|pending| match pending.action {
                PimdirAction::Add {
                    supersedes: Some(superseded),
                    ..
                } if superseded.collection.0 == tasklist_id => Some(superseded.seq),
                _ => None,
            })
            .collect())
    }

    /// The creates a collection has queued, each listed with no id and no
    /// version: an item the next sync pushes, shown before it is applied
    /// so a capture is seen at once. It has no public `seq` until the
    /// owner applies it, and no placeholder stands in for one. A create
    /// whose body is gone is passed over.
    fn pending(&self, tasklist_id: &str) -> Result<Vec<TaskItem>> {
        let mut items = Vec::new();

        let pending = self
            .client
            .reader
            .pending_creates(tasklist_id)
            .map_err(error::pimdir)?;

        for pending in pending {
            let PimdirAction::Add {
                object: Some(hash), ..
            } = &pending.action
            else {
                continue;
            };

            let Some(contents) = self.client.blobs.get(hash)? else {
                warn!(
                    "body blob missing for queued create {} in calendar `{tasklist_id}`",
                    pending.id
                );
                continue;
            };

            items.push(TaskItem {
                id: None,
                tasklist_id: tasklist_id.to_owned(),
                etag: None,
                contents,
            });
        }

        Ok(items)
    }

    /// The stored item behind a public item id, or a clear miss.
    ///
    /// Anything non-numeric is the internal link id or a mistyped
    /// value, and saying so beats a lookup that silently finds nothing.
    pub(crate) fn item(&self, tasklist_id: &str, item_id: &str) -> Result<PimdirItem> {
        let seq = item_id.parse::<i64>().map_err(|_| {
            anyhow!("Invalid pimdir item id `{item_id}`: expected the number a listing showed")
        })?;

        self.client
            .reader
            .get_item(tasklist_id, seq)
            .map_err(error::pimdir)?
            .ok_or_else(|| {
                let message = format!("Item `{item_id}` not found in calendar `{tasklist_id}`");
                coded(ErrorCode::TaskNotFound, message)
            })
    }

    /// Projects a stored item onto the unified type, body when local.
    ///
    /// Empty contents mean two things and only one is ordinary: the
    /// sync has not hydrated the item, or its object's blob is gone,
    /// an inconsistent store, logged since the row renders alike.
    fn item_from(&self, tasklist_id: &str, stored: &PimdirItem) -> Result<TaskItem> {
        let contents = match &stored.object {
            Some(hash) => match self.client.blobs.get(hash)? {
                Some(contents) => contents,
                None => {
                    warn!(
                        "body blob missing for item `{}` in calendar `{tasklist_id}`, \
                         listing it without contents",
                        stored.seq
                    );
                    Vec::new()
                }
            },
            None => Vec::new(),
        };

        Ok(TaskItem {
            id: Some(stored.seq.to_string()),
            tasklist_id: tasklist_id.to_owned(),
            etag: stored.object.as_ref().map(|hash| hash.0.clone()),
            contents,
        })
    }

    /// Stages a body and appends the action naming it to a collection's
    /// queue, as one step, logging and answering the partial supports the
    /// capability gate passed it with, read with the body in hand.
    ///
    /// The producer gates the action on the bytes in hand and, for an
    /// `add`, refuses a link id the collection holds, live or queued
    /// (pimdir STORAGE §15.3), before the body reaches the blob tree: a
    /// refused write leaves nothing behind. Its shared staging lock, held
    /// until the row pins the body, keeps a collector from unlinking it
    /// in between (§8), and it hashes the body under the store's
    /// algorithm and makes it durable before the row references it (§5).
    fn stage(
        &mut self,
        tasklist_id: &str,
        contents: &[u8],
        action: impl FnOnce(PimdirHash) -> PimdirAction,
    ) -> Result<Vec<PimdirPartial>> {
        let enqueued = self
            .client
            .producer()?
            .enqueue_with_body(tasklist_id, contents, action)
            .map_err(staging_error)?;

        for partial in &enqueued.partial {
            warn!("{partial}");
        }
        Ok(enqueued.partial)
    }
}

/// Appends one action naming no body to a collection's queue through
/// `producer`, after the capability gate, logging the partial supports it
/// reports. The producer is the caller's, opened for this write and
/// dropped with it.
fn enqueue(producer: &mut PimdirProducer, tasklist_id: &str, action: &PimdirAction) -> Result<()> {
    let partials = producer.check(tasklist_id, action).map_err(staging_error)?;

    producer
        .enqueue(tasklist_id, action, None)
        .map_err(staging_error)?;

    for partial in &partials {
        warn!("{partial}");
    }
    Ok(())
}

/// What a write the store refuses to stage reads as, carrying the store's
/// code and naming the way out where there is one.
fn staging_error(err: PimdirError) -> anyhow::Error {
    match err {
        PimdirError::Unsupported(refusal) if refusal.capability == CALENDAR_SCHEDULING => {
            CodedError::new(
                ErrorCode::Unsupported,
                format!(
                    "{refusal}; to write it without notifying anyone, first mark its \
                     ORGANIZER and ATTENDEE with SCHEDULE-AGENT=NONE"
                ),
            )
            .into()
        }
        err => error::pimdir(err),
    }
    .context("Stage the pimdir action")
}

/// How the refusal of a write whose `--if-match` names a version the
/// item no longer has starts, a prefix callers may match on.
pub const PRECONDITION_FAILED: &str = "Precondition failed";

/// Fails unless `if_match` names the item's current version, answering
/// the version it matched, `None` with no `if_match`.
///
/// The version is the store's hash of the item's body, the pending
/// queue folded in: the `etag` a read or a listing reports. An item
/// whose body is not local has no version to match. Surrounding double
/// quotes are dropped, so an HTTP-quoted tag matches as well.
fn check_version(
    stored: &PimdirItem,
    tasklist_id: &str,
    item_id: &str,
    if_match: Option<&str>,
) -> Result<Option<PimdirHash>> {
    let Some(expected) = if_match else {
        return Ok(None);
    };
    let expected = expected.trim().trim_matches('"');
    let current = stored.object.as_ref().map(|hash| hash.0.as_str());

    if current == Some(expected) {
        return Ok(stored.object.clone());
    }

    Err(CodedError::new(
        ErrorCode::PreconditionFailed,
        format!(
            "{PRECONDITION_FAILED}: item `{item_id}` in tasklist `{tasklist_id}` is at \
             version `{}`, not `{expected}`; read it again",
            current.unwrap_or("none (body not fetched)"),
        ),
    )
    .into())
}

/// Whether the stored summary proves a local item is not of `kind`, so a
/// listing need not read its body.
///
/// Only a negative answer is drawn, and only from what the format makes
/// true of every resource: one component type, filed in that type's
/// table (pimdir STORAGE Annex A.3). An item with no local body is
/// answered from its summary anyway, without a read, and one a pending
/// `update` repoints (`restaged`) carries a summary of its old body, so
/// neither is ruled out here.
fn ruled_out(stored: &PimdirItem, kind: Option<IcalComponentKind>, restaged: &[i64]) -> bool {
    let Some(kind) = kind else {
        return false;
    };

    if stored.object.is_none() || restaged.contains(&stored.seq) {
        return false;
    }

    let table = match &stored.summary {
        Some(PimdirSummary::Event(_)) => IcalComponentKind::VEvent,
        Some(PimdirSummary::Task(_)) => IcalComponentKind::VTodo,
        Some(PimdirSummary::Journal(_)) => IcalComponentKind::VJournal,
        _ => return false,
    };

    kind != table
}

/// The page a streamed listing keeps: 1-indexed, a `None` size keeping
/// every match, as the unified `paginate` cuts a whole list.
struct Window<T> {
    /// Matches still to pass over before the page starts.
    skip: usize,
    /// The page size, `None` for no cap.
    take: Option<usize>,
    items: Vec<T>,
}

impl<T> Window<T> {
    fn new(page: Option<u32>, page_size: Option<u32>) -> Self {
        let (skip, take) = match page_size {
            None => (0, None),
            Some(size) => {
                let page = page.unwrap_or(1).max(1);
                let skip = ((page - 1) as usize).saturating_mul(size as usize);
                (skip, Some(size as usize))
            }
        };

        Self {
            skip,
            take,
            items: Vec::new(),
        }
    }

    /// Whether the page holds nothing whatever the collection holds.
    fn is_closed(&self) -> bool {
        self.take == Some(0)
    }

    /// Whether the page holds all it takes.
    fn is_full(&self) -> bool {
        self.take.is_some_and(|take| self.items.len() >= take)
    }

    /// Passes over one match when the page has not started yet.
    fn skips(&mut self) -> bool {
        match self.skip {
            0 => false,
            _ => {
                self.skip -= 1;
                true
            }
        }
    }

    /// Keeps one match, breaking once the page is full.
    fn keep(&mut self, item: T) -> ControlFlow<()> {
        self.items.push(item);

        match self.take {
            Some(take) if self.items.len() >= take => ControlFlow::Break(()),
            _ => ControlFlow::Continue(()),
        }
    }

    fn into_items(self) -> Vec<T> {
        self.items
    }
}

/// Whether a stored item is of `kind`.
///
/// A body the sync has not downloaded still answers: the summary table
/// the store filed it in names the component a reader renders the
/// resource as (pimdir STORAGE Annex A.3 to A.5).
fn is_kind(item: &TaskItem, stored: &PimdirItem, kind: IcalComponentKind) -> bool {
    if !item.contents.is_empty() {
        return holds_kind(&item.contents, kind);
    }

    match &stored.summary {
        Some(PimdirSummary::Event(_)) => kind == IcalComponentKind::VEvent,
        Some(PimdirSummary::Task(_)) => kind == IcalComponentKind::VTodo,
        Some(PimdirSummary::Journal(_)) => kind == IcalComponentKind::VJournal,
        _ => false,
    }
}

/// A task projected from the summary the store keeps of it, for a body
/// the sync has not downloaded yet.
fn task_from_summary(seq: i64, summary: &PimdirTaskSummary) -> Task {
    Task {
        id: Some(seq.to_string()),
        uid: summary.uid.clone().unwrap_or_default(),
        summary: summary.summary.clone(),
        start: summary.dtstart.as_ref().map(|time| time.value.clone()),
        due: summary.due.as_ref().map(|time| time.value.clone()),
        status: summary.status.clone(),
        completed: summary.completed.clone(),
        priority: summary.priority,
        percent_complete: summary.percent,
        categories: summary.categories.clone(),
        parent: summary.parent.clone(),
        ..Task::default()
    }
}

/// The refusal of a collection verb, coded `unsupported` and naming the
/// way out.
fn unsupported(verb: &str) -> anyhow::Error {
    let message = format!(
        "pimdir cannot {verb} a tasklist: the store is an offline cache, and its collections \
         come from the sync engine that fills it. Run the operation against the account the \
         store syncs, then sync again."
    );
    coded(ErrorCode::Unsupported, message)
}

#[cfg(test)]
mod tests {
    use io_pimdir::{
        placement::{PimdirLevel, PimdirLinkId},
        summary::calendar::PimdirTaskSummary,
    };
    use pimalaya_cli::error::code_of;

    use crate::{
        config::PimdirConfig,
        error::ErrorCode,
        pimdir::backend::{
            CALENDAR_KIND, PRECONDITION_FAILED, PimdirBackend, is_kind, ruled_out, unsupported,
        },
        shared::{
            item::{TaskItem, TaskItemQuery},
            tasklist::TasklistDiff,
        },
    };
    use ical::component::IcalComponentKind;
    use io_pimdir::{client::reader::PimdirItem, placement::PimdirFlags, summary::PimdirSummary};

    /// The tasklist the server names the default carries the mark, read
    /// from the role the sync engine recorded (pimdir STORAGE §14).
    #[test]
    fn the_default_tasklist_is_the_one_its_store_marks() {
        let dir = tempfile::tempdir().unwrap();
        {
            let store = io_pimdir::client::PimdirStore::open(dir.path())
                .unwrap()
                .for_account("work");
            for id in ["caldav/default", "caldav/team"] {
                store.ensure_collection(id, CALENDAR_KIND).unwrap();
            }
            store
                .set_collection_role("caldav/default", Some("default"))
                .unwrap();
        }

        let mut backend = PimdirBackend::new(PimdirConfig {
            root: dir.path().to_path_buf(),
            account: None,
        })
        .unwrap();
        let defaults: Vec<(String, bool)> = backend
            .list_tasklists()
            .unwrap()
            .into_iter()
            .map(|tasklist| (tasklist.id, tasklist.default))
            .collect();
        assert_eq!(
            defaults,
            [
                ("caldav/default".into(), true),
                ("caldav/team".into(), false)
            ]
        );
    }

    /// One CLI account reads one account of a store: a store grouping
    /// several is refused with `pimdir.account` unset, naming them.
    #[test]
    fn a_store_of_several_accounts_needs_one_named() {
        let dir = tempfile::tempdir().unwrap();
        for (account, collection) in [("home", "home-cal"), ("work", "work-cal")] {
            io_pimdir::client::PimdirStore::open(dir.path())
                .unwrap()
                .for_account(account)
                .ensure_collection(collection, CALENDAR_KIND)
                .unwrap();
        }
        let config = |account: Option<&str>| PimdirConfig {
            root: dir.path().to_path_buf(),
            account: account.map(Into::into),
        };

        let err = PimdirBackend::new(config(None)).err().unwrap();
        assert_eq!(code_of(&err), Some(ErrorCode::StoreAccountAmbiguous));
        let message = format!("{err:#}");
        assert!(message.contains("`home`, `work`"), "{message}");
        assert!(message.contains("pimdir.account"), "{message}");

        let err = PimdirBackend::new(config(Some("perso"))).err().unwrap();
        assert_eq!(code_of(&err), Some(ErrorCode::StoreAccountUnknown));
        assert!(format!("{err:#}").contains("perso"), "{err:#}");

        let ids: Vec<String> = PimdirBackend::new(config(Some("work")))
            .unwrap()
            .list_tasklists()
            .unwrap()
            .into_iter()
            .map(|tasklist| tasklist.id)
            .collect();
        assert_eq!(ids, ["work-cal"]);
    }

    /// A store that fails to open carries the store's code, and one that
    /// exists is said to hold what deleting it would lose.
    #[test]
    fn a_store_failing_to_open_carries_its_code() {
        let dir = tempfile::tempdir().unwrap();
        let config = || PimdirConfig {
            root: dir.path().to_path_buf(),
            account: None,
        };

        let absent = PimdirBackend::new(config()).err().unwrap();
        assert_eq!(code_of(&absent), Some(ErrorCode::StoreUncreated));

        let db = dir.path().join("pimdir.db");
        std::fs::write(&db, "not a database").unwrap();
        let mode = |mode| std::os::unix::fs::PermissionsExt::from_mode(mode);
        std::fs::set_permissions(dir.path(), mode(0o700)).unwrap();
        std::fs::set_permissions(&db, mode(0o600)).unwrap();
        let broken = PimdirBackend::new(config()).err().unwrap();
        assert_eq!(code_of::<ErrorCode>(&broken), None);
        let message = format!("{broken:#}");
        assert!(message.contains("deleting it would lose"), "{message}");
    }

    /// A store a draft of pimdir wrote, every store an io-pimdir 0.x
    /// release made, is refused as `store-version`, never migrated, the
    /// message naming unfog and the way out rather than a deletion.
    #[test]
    fn a_store_of_a_draft_is_refused_as_another_version() {
        let dir = tempfile::tempdir().unwrap();
        drop(io_pimdir::client::PimdirStore::open(dir.path()).unwrap());

        let db = rusqlite::Connection::open(dir.path().join("pimdir.db")).unwrap();
        db.execute_batch("PRAGMA ignore_check_constraints = ON;")
            .unwrap();
        db.execute_batch("UPDATE store_meta SET format_version = 'storage-draft-17'")
            .unwrap();
        drop(db);

        let err = PimdirBackend::new(PimdirConfig {
            root: dir.path().to_path_buf(),
            account: None,
        })
        .err()
        .unwrap();
        assert_eq!(code_of(&err), Some(ErrorCode::StoreVersion));

        let message = format!("{err:#}");
        assert!(message.contains("unfog"), "{message}");
        assert!(message.contains("storage-draft-17"), "{message}");
        assert!(message.contains("never migrated"), "{message}");
        assert!(message.contains("move its directory aside"), "{message}");
    }

    /// A database another program wrote, here one declaring tables at
    /// `user_version` 0, holds none of unfog's queued writes or time
    /// entries, so its refusal does not say deleting it would lose them.
    #[test]
    fn a_foreign_database_is_not_said_to_hold_queued_writes() {
        use std::{
            fs::OpenOptions,
            io::{Seek, SeekFrom, Write},
        };

        let dir = tempfile::tempdir().unwrap();
        drop(io_pimdir::client::PimdirStore::open(dir.path()).unwrap());

        // NOTE: SQLite keeps `PRAGMA user_version` big-endian at offset 60
        // of the database header.
        let mut db = OpenOptions::new()
            .write(true)
            .open(dir.path().join("pimdir.db"))
            .unwrap();
        db.seek(SeekFrom::Start(60)).unwrap();
        db.write_all(&0u32.to_be_bytes()).unwrap();
        drop(db);

        let err = PimdirBackend::new(PimdirConfig {
            root: dir.path().to_path_buf(),
            account: None,
        })
        .err()
        .unwrap();

        assert_eq!(code_of(&err), Some(ErrorCode::StoreForeign));
        let message = format!("{err:#}");
        assert!(message.contains("not a pimdir store"), "{message}");
        assert!(!message.contains("deleting it"), "{message}");
    }

    /// A pimdir store refuses the three tasklist writes coded `unsupported`.
    #[test]
    fn a_tasklist_write_is_refused_as_unsupported() {
        let (_dir, mut backend, _) = store(&[]);

        let create = backend.create_tasklist("x", "X", None, None).unwrap_err();
        let update = backend
            .update_tasklist("x", TasklistDiff::default())
            .unwrap_err();
        let delete = backend.delete_tasklist("x").unwrap_err();

        for err in [create, update, delete] {
            assert_eq!(code_of(&err), Some(ErrorCode::Unsupported), "{err}");
        }
    }

    /// A collection verb is refused coded `unsupported`, pointing at the
    /// sync, for create, update and delete alike.
    #[test]
    fn the_collection_refusal_points_at_the_sync() {
        for verb in ["create", "update", "delete"] {
            let err = unsupported(verb);
            assert_eq!(code_of(&err), Some(ErrorCode::Unsupported));
            let message = err.to_string();
            assert!(message.contains("offline cache"), "{message}");
            assert!(message.contains("sync"), "{message}");
        }
    }
    #[test]
    fn an_undownloaded_item_answers_its_kind_from_its_summary() {
        let task = stored(PimdirSummary::Task(PimdirTaskSummary::default()));
        let bare = PimdirItem {
            summary: None,
            ..task.clone()
        };

        assert!(is_kind(&undownloaded(), &task, IcalComponentKind::VTodo));
        assert!(!is_kind(&undownloaded(), &task, IcalComponentKind::VEvent));
        assert!(!is_kind(&undownloaded(), &bare, IcalComponentKind::VTodo));
    }

    #[test]
    fn a_local_item_of_another_kind_is_ruled_out_unread() {
        let mut task = stored(PimdirSummary::Task(PimdirTaskSummary::default()));
        task.object = Some(io_pimdir::object::PimdirHash("x".into()));

        assert!(ruled_out(&task, Some(IcalComponentKind::VEvent), &[]));
        assert!(!ruled_out(&task, Some(IcalComponentKind::VTodo), &[]));
        assert!(!ruled_out(&task, None, &[]));

        // NOTE: a pending update repoints the body, so the summary beside
        // the row may describe another kind.
        assert!(!ruled_out(&task, Some(IcalComponentKind::VEvent), &[1]));
    }

    /// The unified view of an item the sync has not hydrated.
    fn undownloaded() -> TaskItem {
        TaskItem {
            id: Some("1".into()),
            tasklist_id: "personal".into(),
            etag: None,
            contents: Vec::new(),
        }
    }

    /// A stored row at the `Meta` tier carrying `summary`.
    fn stored(summary: PimdirSummary) -> PimdirItem {
        PimdirItem {
            seq: 1,
            link_id: PimdirLinkId("task@example.org".into()),
            flags: PimdirFlags::default(),
            sort_key: String::new(),
            object: None,
            level: PimdirLevel::Meta,
            summary: Some(summary),
            retention: None,
        }
    }

    /// A task alone in its resource.
    const TASK: &str = "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nPRODID:-//t//t//EN\r\n\
        BEGIN:VTODO\r\nUID:task@example.org\r\nDTSTAMP:20261001T080000Z\r\n\
        SUMMARY:Focus\r\nEND:VTODO\r\nEND:VCALENDAR\r\n";

    /// A store holding one collection, `cal`, carrying `bodies` as items a
    /// sync applied, and the backend over it with their public ids.
    fn store(bodies: &[&str]) -> (tempfile::TempDir, PimdirBackend, Vec<String>) {
        let dir = tempfile::tempdir().unwrap();
        let store = io_pimdir::client::PimdirStore::open(dir.path()).unwrap();
        store.ensure_collection("cal", CALENDAR_KIND).unwrap();
        drop(store);

        let config = || PimdirConfig {
            root: dir.path().to_path_buf(),
            account: None,
        };

        let mut backend = PimdirBackend::new(config()).unwrap();
        for body in bodies {
            backend
                .create_item("cal", body.as_bytes().to_vec())
                .unwrap();
        }

        let mut owner = io_pimdir::client::PimdirStore::open(dir.path())
            .unwrap()
            .for_source("caldav")
            .unwrap();
        owner.drain().unwrap();
        drop(owner);

        let mut backend = PimdirBackend::new(config()).unwrap();
        let ids = backend
            .list_items("cal", TaskItemQuery::default())
            .unwrap()
            .into_iter()
            .map(|item| item.id.unwrap())
            .collect();

        (dir, backend, ids)
    }

    /// The version a listing and a read report is the store's hash of the
    /// body, and a staged update moves it at once.
    #[test]
    fn the_version_is_the_body_hash_and_follows_a_staged_update() {
        let (_dir, mut backend, ids) = store(&[TASK]);

        let read = backend.get_item("cal", &ids[0]).unwrap();
        let listed = backend.list_items("cal", TaskItemQuery::default()).unwrap();
        let etag = read.etag.clone().unwrap();
        assert_eq!(listed[0].etag.as_deref(), Some(etag.as_str()));
        assert_eq!(etag, backend.client.reader.hash(TASK.as_bytes()).0);

        let edited = TASK.replace("SUMMARY:", "SUMMARY:Edited ");
        backend
            .update_item("cal", &ids[0], edited.clone().into_bytes(), Some(&etag))
            .unwrap();

        let moved = backend.get_item("cal", &ids[0]).unwrap().etag.unwrap();
        assert_ne!(moved, etag);
        assert_eq!(moved, backend.client.reader.hash(edited.as_bytes()).0);
    }

    /// A write the owner parks is counted on its calendar's row and
    /// listed with why.
    #[test]
    fn a_parked_write_shows_in_the_status() {
        let (dir, mut backend, _) = store(&[TASK]);
        crate::testing::stage_unchecked(dir.path(), "cal", TASK);
        crate::testing::drain(dir.path());

        let status = backend.status().unwrap();
        assert_eq!(status.calendars[0].parked, 1);
        assert_eq!(status.parked.len(), 1);
        assert_eq!(status.parked[0].collection, "cal");
        assert_eq!(status.parked[0].kind, "add");
        assert!(!status.parked[0].error.is_empty());
        let text = status.to_string();
        assert!(text.contains("Parked by the store's owner"), "{text}");
        assert!(text.contains(&status.parked[0].handle), "{text}");
    }

    /// A create naming a `UID` the calendar holds, live or queued, is
    /// refused before it is staged: the owner would park it, and the task
    /// would never land.
    #[test]
    fn a_create_of_a_held_uid_is_refused_before_it_is_staged() {
        let (_dir, mut backend, _) = store(&[TASK]);
        let pending = |backend: &PimdirBackend| {
            backend
                .client
                .producer()
                .unwrap()
                .pending_actions("cal")
                .unwrap()
                .len()
        };

        let live = backend.create_item("cal", TASK.into()).unwrap_err();
        assert_eq!(pending(&backend), 0);

        let other = TASK.replace("task@", "other@");
        backend.create_item("cal", other.clone().into()).unwrap();
        let queued = backend.create_item("cal", other.into()).unwrap_err();
        assert_eq!(pending(&backend), 1);

        for err in [live, queued] {
            assert_eq!(code_of(&err), Some(ErrorCode::ItemDuplicate));
            assert!(format!("{err:#}").contains("already"), "{err:#}");
        }
    }

    /// A partial support the body asks for, read by the gate with the
    /// body in hand, is reported: a gate run before the body is written
    /// reads none and passes the task as if nothing were asked.
    #[test]
    fn a_partial_support_the_body_asks_for_is_reported() {
        use io_pimdir::{
            capability::{CALENDAR, CALENDAR_SCHEDULING, PimdirCapability, PimdirSupport},
            codec::PimdirAction,
        };

        let (dir, mut backend, _) = store(&[TASK]);
        let mut owner = io_pimdir::client::PimdirStore::open(dir.path())
            .unwrap()
            .for_source("caldav")
            .unwrap();
        let declaration: Vec<_> = CALENDAR
            .iter()
            .map(|name| PimdirCapability {
                collection: None,
                name: name.to_string(),
                support: match *name == CALENDAR_SCHEDULING {
                    true => PimdirSupport::Partial,
                    false => PimdirSupport::Full,
                },
                detail: Some("no counter-proposals".into()),
            })
            .collect();
        owner.declare("caldav", &declaration).unwrap();
        drop(owner);

        let assigned = TASK.replace("task@", "assigned@").replace(
            "SUMMARY",
            "ORGANIZER:mailto:alice@example.org\r\nATTENDEE:mailto:bob@example.org\r\nSUMMARY",
        );
        let partial = backend
            .stage("cal", assigned.as_bytes(), |hash| PimdirAction::Add {
                link_id: None,
                flags: PimdirFlags::default(),
                object: Some(hash),
                supersedes: None,
            })
            .unwrap();

        let named: Vec<(&str, &str)> = partial
            .iter()
            .map(|partial| (partial.source.as_str(), partial.capability.as_str()))
            .collect();
        assert_eq!(named, [("caldav", CALENDAR_SCHEDULING)]);
    }

    #[test]
    fn a_stale_if_match_refuses_the_update_and_the_delete() {
        let (_dir, mut backend, ids) = store(&[TASK]);
        let pending = |backend: &PimdirBackend| {
            backend
                .client
                .producer()
                .unwrap()
                .pending_actions("cal")
                .unwrap()
                .len()
        };

        let update = backend.update_item("cal", &ids[0], TASK.into(), Some("stale"));
        let err = update.unwrap_err();
        assert_eq!(code_of(&err), Some(ErrorCode::PreconditionFailed));
        assert!(err.to_string().starts_with(PRECONDITION_FAILED), "{err}");

        let delete = backend.delete_item("cal", &ids[0], Some("stale"));
        assert!(
            delete
                .unwrap_err()
                .to_string()
                .starts_with(PRECONDITION_FAILED)
        );
        assert_eq!(pending(&backend), 0);

        let etag = backend.get_item("cal", &ids[0]).unwrap().etag.unwrap();
        backend
            .delete_item("cal", &ids[0], Some(&format!("\"{etag}\"")))
            .unwrap();
        assert_eq!(pending(&backend), 1);
        assert!(backend.get_item("cal", &ids[0]).is_err());
    }

    /// A sync landing `body` in `cal` of the store at `root` as the server
    /// item `task.ics`, its body downloaded: a first sync of it, or a
    /// remote change a later one pulls.
    fn synced(root: &std::path::Path, body: &str) {
        use io_pimdir::{
            change::PimdirWriteOp,
            collection::PimdirCollectionId,
            object::PimdirObject,
            placement::{PimdirBase, PimdirHandle, PimdirPlacement, PimdirStatus},
        };

        let mut store = io_pimdir::client::PimdirStore::open(root)
            .unwrap()
            .for_source("caldav")
            .unwrap();
        let hash = store.hash(body.as_bytes());
        store
            .write(vec![
                PimdirWriteOp::StoreObject {
                    object: PimdirObject {
                        hash: hash.clone(),
                        size: body.len(),
                    },
                    body: Some(body.as_bytes().to_vec()),
                },
                PimdirWriteOp::UpsertPlacement(PimdirPlacement {
                    sort_key: Default::default(),
                    collection: PimdirCollectionId("cal".into()),
                    handle: PimdirHandle("task.ics".into()),
                    link_id: Some(PimdirLinkId("task@example.org".into())),
                    object: Some(hash.clone()),
                    level: PimdirLevel::Full,
                    summary: None,
                    flags: PimdirFlags::default(),
                    status: PimdirStatus::Clean,
                    server_object_id: None,
                    conflict_revision: None,
                    conflict_object: None,
                    base: Some(PimdirBase {
                        flags: PimdirFlags::default(),
                        revision: None,
                        object: Some(hash),
                    }),
                    origin: None,
                }),
            ])
            .unwrap();
    }

    /// An edit states the body it read (pimdir STORAGE §15.3): when a
    /// sync replaces that body before the store's owner applies the edit,
    /// the owner parks it rather than overwrite a change it never saw.
    #[test]
    fn an_edit_of_a_body_a_sync_replaced_is_parked() {
        let (dir, _, _) = store(&[]);
        synced(dir.path(), TASK);

        let mut backend = PimdirBackend::new(PimdirConfig {
            root: dir.path().to_path_buf(),
            account: None,
        })
        .unwrap();
        let read = &backend.list_items("cal", TaskItemQuery::default()).unwrap()[0];
        let id = read.id.clone().unwrap();
        let etag = read.etag.clone().unwrap();

        let mine = TASK.replace("SUMMARY:", "SUMMARY:Mine ");
        backend
            .update_item("cal", &id, mine.into_bytes(), Some(&etag))
            .unwrap();

        let theirs = TASK.replace("SUMMARY:", "SUMMARY:Theirs ");
        synced(dir.path(), &theirs);
        crate::testing::drain(dir.path());

        let item = backend.get_item("cal", &id).unwrap();
        assert_eq!(
            String::from_utf8(item.contents).unwrap(),
            theirs,
            "the sync's change kept"
        );
        let status = backend.status().unwrap();
        assert_eq!(status.parked.len(), 1, "{status}");
        assert_eq!(status.parked[0].kind, "update");
        assert!(status.parked[0].error.contains(&etag), "{status}");
    }

    /// A create the store refuses leaves no body behind in objects/.
    #[test]
    fn a_refused_create_leaves_no_body() {
        let (dir, mut backend, _) = store(&[TASK]);
        let bodies = || {
            let mut paths = Vec::new();
            let mut dirs = vec![dir.path().join("objects")];
            while let Some(next) = dirs.pop() {
                for entry in std::fs::read_dir(next).unwrap() {
                    let path = entry.unwrap().path();
                    match path.is_dir() {
                        true => dirs.push(path),
                        false => paths.push(path),
                    }
                }
            }
            paths.sort();
            paths
        };
        let before = bodies();

        let same_uid = TASK.replace("SUMMARY:", "SUMMARY:Again ");
        let err = backend.create_item("cal", same_uid.into()).unwrap_err();
        assert_eq!(code_of(&err), Some(ErrorCode::ItemDuplicate));
        assert_eq!(bodies(), before);
    }

    /// A body is written under the staging lock (pimdir STORAGE §8): while
    /// a collector holds objects.lock, a staged create writes nothing a
    /// collection could unlink, and lands once the collector lets go.
    #[test]
    fn a_collector_holding_the_staging_lock_sees_no_body_written() {
        let (dir, backend, _) = store(&[]);
        let blobs = backend.client.blobs.clone();
        let hash = backend.client.reader.hash(TASK.as_bytes());
        drop(backend);

        let collector = std::fs::OpenOptions::new()
            .create(true)
            .truncate(false)
            .write(true)
            .open(dir.path().join("objects.lock"))
            .unwrap();
        collector.lock().unwrap();

        let root = dir.path().to_path_buf();
        let staging = std::thread::spawn(move || {
            let mut backend = PimdirBackend::new(PimdirConfig {
                root,
                account: None,
            })
            .unwrap();
            backend.create_item("cal", TASK.as_bytes().to_vec())
        });

        let mut written = false;
        for _ in 0..100 {
            if blobs.get(&hash).unwrap().is_some() {
                written = true;
                break;
            }
            std::thread::sleep(std::time::Duration::from_millis(20));
        }

        collector.unlock().unwrap();
        staging.join().unwrap().unwrap();

        assert!(!written, "the body was written outside the staging lock");
        assert!(blobs.get(&hash).unwrap().is_some());
    }

    #[test]
    fn a_task_listing_keeps_the_vtodos_alone() {
        let event = "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nPRODID:-//t//t//EN\r\n\
            BEGIN:VEVENT\r\nUID:event@example.org\r\nDTSTAMP:20261001T080000Z\r\n\
            DTSTART:20261005T090000Z\r\nEND:VEVENT\r\nEND:VCALENDAR\r\n";
        let (_dir, mut backend, ids) = store(&[TASK, event]);
        assert_eq!(ids.len(), 2);

        let query = TaskItemQuery {
            kind: Some(IcalComponentKind::VTodo),
            ..Default::default()
        };
        let items = backend.list_items("cal", query).unwrap();

        assert_eq!(items.len(), 1);
        assert_eq!(items[0].contents, TASK.as_bytes());
    }
}
