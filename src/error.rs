//! # Error codes
//!
//! A stable, machine-readable name for the failures a caller is expected
//! to act on, printed as `code` beside the message under `--json`.
//!
//! The message stays for humans and may be reworded at any time; the
//! code is the contract. A failure with no code prints as before, with
//! no `code` field. The mechanism (`CodedError`, `code_of`, the report)
//! lives in `pimalaya_cli::error`; only the vocabulary is unfog's.

#[cfg(feature = "pimdir")]
use io_pimdir::{client::PimdirError, sql::FORMAT_VERSION, version::PimdirFormatRefusal};
#[cfg(feature = "pimdir")]
use pimalaya_cli::error::CodedError;
use schemars::JsonSchema;
use serde::Serialize;

/// The stable codes, each serialised in kebab-case.
#[derive(Clone, Copy, Debug, Eq, PartialEq, Serialize, JsonSchema)]
#[serde(rename_all = "kebab-case")]
pub enum ErrorCode {
    /// The item is listed but its body is not local yet: a sync will
    /// bring it, so the caller waits rather than reports a loss.
    #[cfg(feature = "pimdir")]
    BodyPending,
    /// The task is a create queued for the next sync, which
    /// gives it its id: the caller syncs, then edits it.
    ItemQueued,
    /// `task start` or `import` meets time to keep and an account naming
    /// no `time.collection` to keep it in: the caller sets one.
    TimeCollectionMissing,
    /// A write named, by `--if-match`, a version the item no longer has:
    /// the caller reads it again rather than overwrites a change.
    #[cfg(feature = "pimdir")]
    PreconditionFailed,
    /// A failure of the pimdir store, under the code io-pimdir gives it
    /// (`PimdirError::code()`): `store-version` (a store of another
    /// format: sync a draft's with its engine and set it aside, upgrade
    /// unfog for a later one), `store-not-current` (run the store's sync
    /// engine), `store-uncreated`, `store-foreign` (another program's
    /// database), `store-busy`, `item-duplicate` (the store holds that
    /// `UID`, live or queued), `unsupported`, and the others io-pimdir
    /// documents.
    #[cfg(feature = "pimdir")]
    #[serde(untagged)]
    Pimdir(&'static str),
}

/// A failure of the pimdir store as unfog reports it: the store's own
/// message, carrying its code under `--json`.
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

    CodedError::new(ErrorCode::Pimdir(err.code()), message).into()
}
