//! # Item
//!
//! The iCalendar object resource shared by every backend: the raw bytes a
//! task is projected from.
//!
//! [`TaskItem`] is the raw view: an id, an optional entity tag, and the bytes
//! verbatim. unfog never rewrites bytes it was not asked to change, so what a
//! backend stored is what a read returns.

use std::str;

use anyhow::Result;
use base64_codec::codec::Base64Codec;
use ical::component::IcalComponentKind;
use pimalaya_cli::error::CodedError;
use schemars::JsonSchema;
use serde::{Deserialize, Serialize};

use crate::error::ErrorCode;

/// A calendar object resource: one iCalendar file.
///
/// A collection may mix component kinds (VTODO, VEVENT, VJOURNAL): the
/// task commands keep the VTODOs.
#[derive(Clone, Debug, Default, Eq, PartialEq, Deserialize, Serialize, JsonSchema)]
#[serde(rename_all = "camelCase")]
pub struct TaskItem {
    /// Backend-specific identifier the other commands address it by,
    /// `None` for a pimdir create queued for the next sync, which gives it
    /// one: no placeholder stands in for an id the item does not have.
    pub id: Option<String>,
    /// The tasklist the item lives in.
    pub tasklist_id: String,
    /// Entity tag, for the backends offering optimistic concurrency.
    #[serde(default)]
    pub etag: Option<String>,
    /// Raw iCalendar bytes, exactly as the backend stored them.
    #[serde(default)]
    pub contents: Vec<u8>,
}

impl TaskItem {
    /// The id a write addresses the item by, refused for a pimdir create
    /// queued for the next sync: it has none until a sync applied it.
    pub fn handle(&self) -> Result<&str> {
        self.id.as_deref().ok_or_else(|| queued(&self.tasklist_id))
    }
}

/// The refusal of a write to a task of `tasklist` queued for the next
/// sync, naming the way out.
fn queued(tasklist: &str) -> anyhow::Error {
    CodedError::new(
        ErrorCode::TaskQueued,
        format!(
            "The task is a create of tasklist `{tasklist}` queued for the next sync, which \
             gives it an id; run a sync, then edit it"
        ),
    )
    .into()
}

/// What narrows an item listing, and in which order.
///
/// The kind is applied before the page, so a page of tasks is a page of
/// VTODOs rather than the VTODOs among a page of any kind.
#[cfg_attr(
    not(any(feature = "vdir", feature = "caldav", feature = "pimdir")),
    allow(dead_code)
)]
#[derive(Clone, Copy, Debug, Default)]
pub struct TaskItemQuery {
    /// 1-indexed page, `None` being the first.
    pub page: Option<u32>,
    /// Items per page, `None` returning the whole listing.
    pub page_size: Option<u32>,
    /// Component kind to keep, `None` keeping every kind.
    pub kind: Option<IcalComponentKind>,
}

/// A queued write the store's owner parked: judged unappliable, it stays
/// in the queue, never applied nor pushed, until someone acts on it
/// (pimdir STORAGE §15.2). Only the pimdir backend queues writes.
#[derive(Clone, Debug, Eq, PartialEq, Serialize, JsonSchema)]
#[serde(rename_all = "camelCase")]
pub struct ParkedAction {
    /// The queue row: a parked write addresses no task, so its row is the
    /// only id it has.
    pub row: i64,
    /// The row's handle, its id under the store's identity (pimdir STORAGE
    /// §4.5), which `pimdir queue show` and `cancel` take and check.
    pub handle: String,
    /// The tasklist the write was for, as a queue row names it.
    pub collection: String,
    /// The write's kind, as the queue spells it: `add`, `update`,
    /// `remove`, and so on.
    pub kind: String,
    /// Why the owner parked it.
    pub error: String,
}

/// iCalendar bytes as JSON carries them, never decoded lossily: the text
/// when they are valid UTF-8, their base64 otherwise, as calendula
/// carries an event.
#[derive(Clone, Debug, Default, Eq, PartialEq, Serialize, JsonSchema)]
#[serde(rename_all = "camelCase")]
pub struct ItemContents {
    /// The iCalendar text, or its base64 when `encoding` is `base64`.
    pub contents: String,
    /// How `contents` spells the bytes: `utf-8` for the text itself,
    /// `base64` for bytes that are not valid UTF-8.
    pub encoding: ItemEncoding,
}

impl ItemContents {
    /// The contents of `bytes`, no bytes the empty text.
    pub fn of(bytes: &[u8]) -> Self {
        let (contents, encoding) = match str::from_utf8(bytes) {
            Ok(text) => (text.to_owned(), ItemEncoding::Utf8),
            Err(_) => (base64(bytes), ItemEncoding::Base64),
        };

        Self { contents, encoding }
    }
}

/// How an item's `contents` spells its bytes.
#[derive(Clone, Copy, Debug, Default, Eq, PartialEq, Serialize, JsonSchema)]
pub enum ItemEncoding {
    /// The text itself, the bytes being valid UTF-8.
    #[default]
    #[serde(rename = "utf-8")]
    Utf8,
    /// The standard base64 alphabet, padded (RFC 4648 §4), the bytes not
    /// being valid UTF-8.
    #[serde(rename = "base64")]
    Base64,
}

/// The standard base64 alphabet of `bytes`, padded, an ASCII string.
fn base64(bytes: &[u8]) -> String {
    let mut encoded = Vec::new();
    Base64Codec::default().encode_vec(bytes, &mut encoded);
    String::from_utf8(encoded).unwrap_or_default()
}
