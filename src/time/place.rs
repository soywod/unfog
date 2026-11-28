//! # Time places
//!
//! Where an account's time entries live: the calendar `time.collection`
//! names, on the backend of the account `time.account` names, else of the
//! account itself. unfog keeps no entry anywhere else: offline, a pimdir
//! store is the backend.

use anyhow::Result;
use pimalaya_cli::error::CodedError;

use crate::{error::ErrorCode, scope::Scope, shared::client::TaskClient, time::entry::RawItem};

/// The calendar holding an account's time entries.
#[derive(Clone, Debug, Eq, Hash, PartialEq)]
pub struct TimePlace {
    /// The index of the account whose client reaches the calendar.
    pub account: usize,
    /// The calendar's id on that account's backend.
    pub collection: String,
}

impl TimePlace {
    /// The place of the account at `index`, `None` when it names no
    /// `time.collection`: the one `time.account` names holds it, else
    /// that account.
    pub fn of(scope: &mut Scope, index: usize) -> Result<Option<Self>> {
        let Some(collection) = scope.client(index).account.time_collection.clone() else {
            return Ok(None);
        };

        let account = match scope.client(index).account.time_account.clone() {
            Some(name) if name != scope.name(index) => scope.open(&name)?,
            _ => index,
        };

        Ok(Some(Self {
            account,
            collection,
        }))
    }

    /// The place of the account at `index`, refused coded
    /// `time-collection-missing` when it names none.
    pub fn required(scope: &mut Scope, index: usize) -> Result<Self> {
        match Self::of(scope, index)? {
            Some(place) => Ok(place),
            None => Err(missing(Some(scope.name(index)))),
        }
    }

    /// How a report names the place.
    pub fn describe(&self, scope: &Scope) -> String {
        format!(
            "calendar `{}` of account `{}`",
            self.collection,
            scope.name(self.account)
        )
    }

    /// Lists the items of the calendar, the creates a pimdir store
    /// queued for its next sync included.
    pub fn list(&self, client: &mut TaskClient) -> Result<Vec<RawItem>> {
        Ok(client
            .list_items(&self.collection, Default::default())?
            .into_iter()
            .map(|item| RawItem {
                id: item.id,
                etag: item.etag,
                contents: item.contents,
            })
            .collect())
    }

    /// Writes a new entry item.
    pub fn create(&self, client: &mut TaskClient, contents: Vec<u8>) -> Result<()> {
        client.create_item(&self.collection, contents)?;
        Ok(())
    }

    /// Removes the entry item `id`, gated on `etag` where the backend
    /// keeps one.
    pub fn delete(&self, client: &mut TaskClient, id: &str, etag: Option<&str>) -> Result<()> {
        client.delete_item(&self.collection, id, etag)
    }
}

/// The refusal of tracking time for the account `account`, the one the
/// command runs on when `None`, which names no calendar to keep it in.
pub fn missing(account: Option<&str>) -> anyhow::Error {
    let account = match account {
        Some(name) => format!("Account `{name}`"),
        None => String::from("The account"),
    };

    CodedError::new(
        ErrorCode::TimeCollectionMissing,
        format!(
            "{account} names no calendar for time entries; set time.collection to a \
             calendar taking VEVENT, best one of its own (a tasklist unfog creates takes VTODO \
             alone)"
        ),
    )
    .into()
}
