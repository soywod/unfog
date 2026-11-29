//! # Item
//!
//! The iCalendar object resource shared by every backend: the raw bytes a
//! task is projected from.
//!
//! [`TaskItem`] is the raw view: an id, an optional entity tag, and the bytes
//! verbatim. unfog never rewrites bytes it was not asked to change, so what a
//! backend stored is what a read returns.

use anyhow::Result;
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
    /// The tasklist the write was for.
    pub tasklist: String,
    /// What the write was: `add`, `update`, `remove`, and so on.
    pub action: String,
    /// When it was queued, RFC 3339.
    pub created_at: String,
    /// Why the owner parked it.
    pub error: String,
}
