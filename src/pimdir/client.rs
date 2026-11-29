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

use anyhow::{Context, Result};
use io_pimdir::client::{
    PimdirError, PimdirNotCurrent, blobs::PimdirBlobs, producer::PimdirProducer,
    reader::PimdirReader,
};

use pimalaya_cli::error::CodedError;

use crate::{
    config::PimdirConfig,
    error::{self, ErrorCode},
    pimdir::backend::CALENDAR_KIND,
};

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
    pub(crate) root: PathBuf,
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

        let account = resolve_account(&reader, config.account.clone())?;

        Ok(Self {
            reader,
            blobs,
            root,
            account,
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
/// for its next sync, so the message says that deleting it loses them. A
/// database another program wrote (`store-foreign`) holds none, and is
/// not said to.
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
            "Open pimdir store `{}`; deleting it would lose the writes queued for its next sync",
            root.display()
        )),
    }
}

/// The account this client reads, configured or derived (pimdir STORAGE
/// §9.2): one CLI account reads one account of a store, the views across
/// the accounts of a shared store being the apps'.
///
/// A store one account syncs groups its collections under that name, or
/// under none, so the common case needs no configuration. A store whose
/// calendars several accounts hold is what `pimdir.account` answers:
/// leaving it unset there is refused coded `store-account-ambiguous`
/// rather than merging their tasklists into one view, an account holding
/// no calendar not counted, and naming an account the store does not
/// hold is refused coded `store-account-unknown`.
fn resolve_account(reader: &PimdirReader, configured: Option<String>) -> Result<Option<String>> {
    let accounts_of = |kind| reader.accounts_of(kind).map_err(error::pimdir);

    let names = |accounts: &[Option<String>]| {
        accounts
            .iter()
            .map(|account| format!("`{}`", account.as_deref().unwrap_or("<ungrouped>")))
            .collect::<Vec<_>>()
            .join(", ")
    };

    if let Some(account) = &configured {
        let accounts = accounts_of(None)?;

        if !accounts.is_empty() && !accounts.contains(&configured) {
            let message = format!(
                "The pimdir store holds no account `{account}` ({}); fix `pimdir.account`",
                names(&accounts),
            );
            return Err(CodedError::new(ErrorCode::StoreAccountUnknown, message).into());
        }

        return Ok(configured);
    }

    let accounts = accounts_of(Some(CALENDAR_KIND))?;

    match accounts.as_slice() {
        [] | [_] => Ok(accounts.into_iter().next().flatten()),
        _ => {
            let message = format!(
                "The pimdir store holds several accounts of tasklists ({}); name one with \
                 `pimdir.account`",
                names(&accounts),
            );
            Err(CodedError::new(ErrorCode::StoreAccountAmbiguous, message).into())
        }
    }
}
