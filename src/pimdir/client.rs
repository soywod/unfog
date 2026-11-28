//! # Pimdir client
//!
//! unfog's wrapper around [`io_pimdir`]'s reader and producer
//! roles. The store belongs to the sync engine, not to unfog.
//!
//! Reads go through [`PimdirReader`], which takes no lock (pimdir STORAGE
//! §8) and carries no write, so a sync in flight neither blocks unfog
//! nor is blocked by it. Writes go through [`PimdirProducer`], which
//! takes the shared staging lock from before a body is written until
//! the action pinning it is enqueued, and never mutates the index.
//!
//! The reader folds the queue's pending actions over the committed rows
//! (pimdir STORAGE §15.4), so an action this process staged reads back
//! before the store's owner applies it.

use std::path::{Path, PathBuf};

use anyhow::{Context, Result, bail};
use io_pimdir::client::{
    PimdirError, PimdirNotCurrent, blobs::PimdirBlobs, producer::PimdirProducer,
    reader::PimdirReader,
};

use crate::{config::PimdirConfig, error};

/// The process name each staged action records (pimdir STORAGE §15.1).
///
/// Diagnostic only: it says who asked, never who applies.
const PRODUCER: &str = "unfog";

/// A live pimdir client: a lock-free reader over the store and blobs.
///
/// A write opens a producer of its own and drops it, so this handle
/// never holds anything a sync has to wait on.
pub struct PimdirClient {
    /// The lock-free reader every read goes through.
    pub(crate) reader: PimdirReader,
    /// The blob store item bodies are read from, read-only: a write stages
    /// its body through its producer, under the staging lock.
    pub(crate) blobs: PimdirBlobs,
    /// The expanded store root, which a producer is opened against.
    root: PathBuf,
    /// The account collections are grouped under, `None` when the store
    /// groups none.
    pub(crate) account: Option<String>,
}

impl PimdirClient {
    /// Opens the pimdir store at the configured root to read.
    ///
    /// The store must exist: a reader creates nothing, the schema being
    /// the owner's to write, so a root holding no store fails here
    /// rather than listing an empty calendar set.
    ///
    /// The root arrives shell-expanded, [`PimdirConfig::root`] doing it
    /// at deserialize.
    pub fn new(config: PimdirConfig) -> Result<Self> {
        let root = config.root.clone();

        let reader = PimdirReader::open(&root)
            .map(PimdirReader::with_pending)
            .map_err(|err| open_error(&root, err))?;
        let blobs = reader.blobs();

        // NOTE: one CLI account reads one account of a store; the views
        // across the accounts of a shared store are the apps' (pimdir
        // STORAGE §9.2).
        if config.account.is_none() {
            let accounts = reader.list_accounts().map_err(error::pimdir)?;

            if accounts.len() > 1 {
                let names: Vec<String> = accounts.iter().map(|name| format!("`{name}`")).collect();
                bail!(
                    "Pimdir store `{}` groups the accounts {}; set `pimdir.account` to the one \
                     this account reads",
                    root.display(),
                    names.join(", "),
                );
            }
        }

        Ok(Self {
            reader,
            blobs,
            root,
            account: config.account.clone(),
        })
    }

    /// Opens a producer for one staging window.
    ///
    /// The enqueue-only role takes the shared lock, not the owner's
    /// exclusive one, so it keeps no sync out. Opened per write: the
    /// lock spans the window between a body landing and its row, so the
    /// body is staged through this producer, the reader's blobs being
    /// read-only.
    pub(crate) fn producer(&self) -> Result<PimdirProducer> {
        let producer = PimdirProducer::open(&self.root, PRODUCER)
            .map_err(error::pimdir)
            .with_context(|| format!("Stage into pimdir store `{}`", self.root.display()))?;

        Ok(match self.account.clone() {
            Some(account) => producer.for_account(account),
            None => producer,
        })
    }
}

/// The failure to open the store at `root` to read, carrying the store's
/// code.
///
/// A store that exists keeps what no sync brings back, the writes queued
/// for its next sync and the time entries kept on this device, so the
/// message says that deleting it loses them. A database another program
/// wrote (`store-foreign`) holds none of them, and is not said to.
pub(crate) fn open_error(root: &Path, err: PimdirError) -> anyhow::Error {
    let holds_nothing = matches!(
        err,
        PimdirError::Uncreated
            | PimdirError::NotCurrent(PimdirNotCurrent::Absent)
            | PimdirError::Foreign
    );
    let err = error::pimdir(err);

    match holds_nothing {
        true => err.context(format!("Open pimdir store `{}`", root.display())),
        false => err.context(format!(
            "Open pimdir store `{}`; deleting it would lose the writes queued for its next \
             sync and the time entries kept on this device",
            root.display()
        )),
    }
}
