//! # Error codes
//!
//! A stable, machine-readable name for the failures a caller is expected
//! to act on, printed as `code` beside the message under `--json`.
//!
//! The message stays for humans and may be reworded at any time; the
//! code is the contract. A failure with no code prints `code: null`. The
//! mechanism (`CodedError`, `code_of`, the report) lives in
//! `pimalaya_cli::error`; only the vocabulary is unfog's. A pimdir store
//! failure takes the code io-pimdir gives it when it is one the family
//! relays ([`PIMDIR_CODES`]), and an account pimalaya-config could not
//! take one of the `account-*` codes, read from its `AccountError`:
//! [`code`] walks the chain through them, and pimalaya-cli's `with_code`
//! hands the code to the failure object, which reads coded errors alone.

use anyhow::Error;
#[cfg(feature = "pimdir")]
use io_pimdir::{client::PimdirError, sql::FORMAT_VERSION, version::PimdirFormatRefusal};
use pimalaya_cli::error::{CodedError, code_of};
use pimalaya_config::toml::AccountError;
use schemars::JsonSchema;
use serde::Serialize;

/// The stable codes, each serialised in kebab-case.
///
/// Declared in every build, whatever the backends compiled in, so the
/// `unfog-error` schema a caller reads does not change with them: a
/// build raises only the codes of its backends.
#[allow(dead_code)]
#[derive(Clone, Copy, Debug, Eq, PartialEq, Serialize, JsonSchema)]
#[serde(rename_all = "kebab-case")]
pub enum ErrorCode {
    /// No account of the configuration has the name `-a` gives, `default`
    /// included: the caller names one the configuration holds, or omits
    /// `-a` to take the account marked default.
    AccountMissing,
    /// No `-a` names an account and none is marked `default = true`: the
    /// caller names one or marks one.
    AccountDefaultMissing,
    /// No `-a` names an account and several are marked `default = true`,
    /// the configuration layers merged: the caller keeps one.
    AccountDefaultSeveral,
    /// The account's backend is one this build leaves out, its block
    /// loaded unread: the caller rebuilds with its cargo feature, or picks
    /// another backend of the account with `--backend`.
    BackendNotBuilt,
    /// The backend the command runs against does not serve the verb or a
    /// flag it was given (`account capability` lists what it serves):
    /// nothing was reached; the message names a backend of the account
    /// serving it, which `--backend` selects.
    CapabilityMissing,
    /// No task of the scope has the handle or the `UID` prefix the
    /// command names.
    TaskNotFound,
    /// The `UID` prefix the command names matches several tasks, which
    /// the message names: the caller gives more of it.
    TaskAmbiguous,
    /// A source holds no VTODO, or several that are not one recurring
    /// task, where a write takes one task.
    TaskInvalid,
    /// The task is a create queued for the next sync, which gives it its
    /// id: the caller syncs, then edits it.
    TaskQueued,
    /// The tasklist a command names does not exist.
    TasklistNotFound,
    /// A create names a tasklist that exists already: nothing was
    /// written.
    TasklistDuplicate,
    /// A command names no tasklist and the account sets none: the caller
    /// passes `-l/--tasklist` or sets `tasklist.default`.
    TasklistDefaultMissing,
    /// `task start` or `import` meets time to keep and an account naming
    /// no `time.collection` to keep it in: the caller sets one.
    TimeCollectionMissing,
    /// The item is listed but its body is not local yet: a sync will
    /// bring it, so the caller waits rather than reports a loss.
    BodyPending,
    /// A write named, by its version, an item that changed since: the
    /// caller reads it again rather than overwrites a change.
    PreconditionFailed,
    /// A create names a `UID` its tasklist holds, live or queued.
    ItemDuplicate,
    /// `pimdir.account` is unset and several accounts of the pimdir
    /// store hold calendars: the caller names one.
    StoreAccountAmbiguous,
    /// `pimdir.account` names no account of the pimdir store: the
    /// caller fixes it.
    StoreAccountUnknown,
    /// The pimdir store has no schema yet: its sync engine creates it.
    StoreUncreated,
    /// The pimdir store is of a format version unfog does not open: an
    /// earlier sync engine's (any draft's) is synced by it then set
    /// aside, a later one needs unfog upgraded.
    StoreVersion,
    /// The pimdir database is not a pimdir store: another program wrote
    /// it.
    StoreForeign,
    /// The pimdir store's two version stamps disagree, or its schema is
    /// not the canonical one.
    StoreCorrupt,
    /// The pimdir store holds no schema yet and the verb creates none.
    StoreNotCurrent,
    /// The pimdir store names its bodies by a hash this unfog does not
    /// know: upgrade unfog.
    StoreHashAlgo,
    /// The pimdir store's sync state was written by another version of
    /// its sync engine.
    SyncVersion,
    /// Another process holds the pimdir store: retry.
    StoreBusy,
    /// A sync owns the pimdir store: retry once it ends.
    StoreOwned,
    /// A producer is staging a body in the pimdir store: retry.
    StoreStaging,
    /// A pimdir store verb is between two of its chunks: retry.
    StoreInFlight,
    /// A path of the pimdir store is a link or another user can reach it:
    /// restrict it.
    StoreExposed,
    /// The pimdir store is not the one that answered a queue row's
    /// handle, a copy restored since.
    StoreReset,
    /// A pimdir store handle was bound to a source of an empty id.
    SourceEmpty,
    /// The lock file of the pimdir store was removed or replaced under a
    /// write: nothing was queued; retry.
    LockReplaced,
    /// A pimdir write carries a flag the store cannot hold.
    FlagInvalid,
    /// A pimdir queue action's payload is one its schema refuses.
    ActionMalformed,
    /// The pimdir conflict holds a body nobody has read.
    ConflictUnread,
    /// The tasklist, or a source of the pimdir store, does not support the
    /// write (a task into a calendar taking none among them): nothing was
    /// written nor queued.
    Unsupported,
    /// No source of the pimdir store can perform the write: nothing was
    /// queued.
    NoPerformer,
    /// Several sources of the pimdir store can perform the write and none
    /// is chosen: nothing was queued.
    AmbiguousPerformer,
    /// No pimdir queue row of the account has the id given: nothing was
    /// read or cancelled.
    RowNotFound,
    /// The command asks to confirm, and no terminal can answer: pass
    /// `--yes`. Nothing was done.
    ConfirmationRequired,
    /// A command would read its input off stdin, or run a composer or the
    /// interactive clarification, inside a session, which reads its
    /// commands there: the caller passes the input as text or flags.
    StdinTaken,
    /// Inside an MCP server started without `--allow-send`, a write would
    /// touch a task naming an attendee, whom the server or a sync may
    /// notify: nothing was written.
    SendingClosed,
}

/// The pimdir codes unfog relays, by io-pimdir's spelling, which
/// serialises each: calendula's, but the index and query ones, unfog
/// running no search.
#[cfg(feature = "pimdir")]
const PIMDIR_CODES: &[(&str, ErrorCode)] = &[
    ("store-version", ErrorCode::StoreVersion),
    ("store-uncreated", ErrorCode::StoreUncreated),
    ("store-foreign", ErrorCode::StoreForeign),
    ("store-corrupt", ErrorCode::StoreCorrupt),
    ("store-not-current", ErrorCode::StoreNotCurrent),
    ("store-hash-algo", ErrorCode::StoreHashAlgo),
    ("sync-version", ErrorCode::SyncVersion),
    ("store-busy", ErrorCode::StoreBusy),
    ("store-owned", ErrorCode::StoreOwned),
    ("store-staging", ErrorCode::StoreStaging),
    ("store-in-flight", ErrorCode::StoreInFlight),
    ("store-exposed", ErrorCode::StoreExposed),
    ("store-reset", ErrorCode::StoreReset),
    ("source-empty", ErrorCode::SourceEmpty),
    ("lock-replaced", ErrorCode::LockReplaced),
    ("item-duplicate", ErrorCode::ItemDuplicate),
    ("flag-invalid", ErrorCode::FlagInvalid),
    ("action-malformed", ErrorCode::ActionMalformed),
    ("conflict-unread", ErrorCode::ConflictUnread),
    ("unsupported", ErrorCode::Unsupported),
    ("no-performer", ErrorCode::NoPerformer),
    ("ambiguous-performer", ErrorCode::AmbiguousPerformer),
];

impl ErrorCode {
    /// The code of a pimdir failure, `None` for one the caller cannot act
    /// on (an SQL, I/O or JSON failure).
    #[cfg(feature = "pimdir")]
    pub fn of_pimdir(err: &PimdirError) -> Option<Self> {
        let code = err.code();
        PIMDIR_CODES
            .iter()
            .find(|(pimdir, _)| *pimdir == code)
            .map(|(_, ours)| *ours)
    }
}

/// A failure of the pimdir store as unfog reports it: the store's own
/// message, carrying the code of [`ErrorCode`] io-pimdir's maps to, none
/// for an SQL, I/O or JSON failure.
///
/// A store of another format version is worded by io-pimdir's
/// [`PimdirFormatRefusal`], naming unfog, the one wording of the family,
/// which says what to run or upgrade and never to delete the store.
#[cfg(feature = "pimdir")]
pub fn pimdir(err: PimdirError) -> anyhow::Error {
    let message = match &err {
        PimdirError::Version { found } => PimdirFormatRefusal {
            found: found.as_deref(),
            own: FORMAT_VERSION,
            program: "unfog",
        }
        .to_string(),
        err => err.to_string(),
    };

    match ErrorCode::of_pimdir(&err) {
        Some(code) => CodedError::new(code, message).into(),
        None => anyhow::Error::new(err),
    }
}

/// A refusal under `backend-not-built`: the account's `backend` block
/// loaded unread, this build leaving that backend out, naming the first of
/// the account's `built` backends, which `--backend` reaches instead.
pub fn backend_not_built(backend: &str, built: &[&str]) -> Error {
    let mut message = crate::backend::not_built(backend);

    if let Some(other) = built.first() {
        message.push_str(&format!(
            "; this account's {other} backend is built (`--backend {other}`)"
        ));
    }

    coded(ErrorCode::BackendNotBuilt, message)
}

/// A failure of the pimdir store as [`pimdir`] reports it, under
/// `context`, the outermost message.
#[cfg(feature = "pimdir")]
pub fn store_error(err: PimdirError, context: impl std::fmt::Display) -> Error {
    pimdir(err).context(context.to_string())
}

/// A failure under `code`, its message `message`.
pub fn coded(code: ErrorCode, message: impl Into<String>) -> Error {
    CodedError::new(code, message).into()
}

/// The code `err`'s chain carries for the failure object: a coded error's,
/// else that of the [`AccountError`] pimalaya-config raised taking the
/// account `-a` names, or the one marked default.
pub fn code(err: &Error) -> Option<ErrorCode> {
    code_of(err).or_else(|| account_code(err))
}

/// The code of the [`AccountError`] in `err`'s chain.
fn account_code(err: &Error) -> Option<ErrorCode> {
    let err = err
        .chain()
        .find_map(|cause| cause.downcast_ref::<AccountError>())?;

    Some(match err {
        AccountError::Missing { .. } => ErrorCode::AccountMissing,
        AccountError::NoDefault => ErrorCode::AccountDefaultMissing,
        AccountError::SeveralDefaults(_) => ErrorCode::AccountDefaultSeveral,
    })
}

#[cfg(all(test, feature = "pimdir"))]
mod tests {
    use pimalaya_cli::error::code_of;

    use crate::error::{ErrorCode, pimdir};

    /// A relayed pimdir code keeps io-pimdir's spelling, and a failure the
    /// caller cannot act on carries none.
    #[test]
    fn a_relayed_pimdir_code_keeps_io_pimdirs_spelling() {
        for (spelling, code) in super::PIMDIR_CODES {
            let json = serde_json::to_value(code).unwrap();
            assert_eq!(json, *spelling);
        }

        let busy = pimdir(io_pimdir::client::PimdirError::Busy);
        assert_eq!(code_of(&busy), Some(ErrorCode::StoreBusy));
    }
}
