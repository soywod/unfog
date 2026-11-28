//! # Error codes
//!
//! A stable, machine-readable name for the failures a caller is expected
//! to act on, printed as `code` beside the message under `--json`.
//!
//! The message stays for humans and may be reworded at any time; the
//! code is the contract. A failure with no code prints as before, with
//! no `code` field. The mechanism (`CodedError`, `code_of`, the report)
//! lives in `pimalaya_cli::error`; only the vocabulary is unfog's.

use anyhow::Error;
#[cfg(feature = "pimdir")]
use io_pimdir::{client::PimdirError, sql::FORMAT_VERSION, version::PimdirFormatRefusal};
#[cfg(feature = "pimdir")]
use pimalaya_cli::error::CodedError;
use pimalaya_cli::error::code_of;
use pimalaya_config::toml::AccountError;
use schemars::JsonSchema;
use serde::Serialize;

/// The stable codes, each serialised in kebab-case.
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
    /// `pimdir.account` is unset and several accounts of the pimdir
    /// store hold calendars: the caller names one.
    #[cfg(feature = "pimdir")]
    StoreAccountAmbiguous,
    /// `pimdir.account` names no account of the pimdir store: the
    /// caller fixes it.
    #[cfg(feature = "pimdir")]
    StoreAccountUnknown,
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
