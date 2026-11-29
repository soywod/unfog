//! # Pimdir status
//!
//! The `pimdir status` command and the report it renders.

use std::fmt;

use anyhow::Result;
use clap::Parser;
use pimalaya_cli::{columns::Columns, fields::Fields, printer::Printer, sanitize::text};
use schemars::JsonSchema;
use serde::Serialize;

use crate::{pimdir::backend::PimdirBackend, shared::item::ParkedAction};

/// Report what the local pimdir store holds.
///
/// Shows the account this client reads, every account the store groups
/// collections under, one row per calendar with how many of its items
/// carry a local body, how many creations are still queued and how many
/// writes the store's sync parked, then each parked write and why, and
/// every task a server refused for good.
///
/// A calendar whose items list but do not read is waiting on a sync to
/// hydrate them, and this is where to see that coming. A parked write
/// never lands: it is shown by its queue row handle, which `pimdir queue
/// cancel` cancels it by, `pimdir queue list` listing every row. A refused
/// task was applied in the store, but a server refused for good the change
/// it led to: the sync engine holds that change, pushing it again only
/// once the task is edited or removed (pimdir STORAGE §15.4).
///
/// JSON output: `{"account", "accounts", "calendars": [{"id", "name",
/// "total", "hydrated", "queued", "parked"}], "parked": [{"row", "handle",
/// "collection", "kind", "error"}], "refused": [{"collection", "itemId",
/// "source", "reason", "refusedAt"}]}`, `kind` as the queue spells it.
#[derive(Debug, Parser)]
pub struct PimdirStatusCommand;

impl PimdirStatusCommand {
    pub fn execute(self, printer: &mut impl Printer, mut backend: PimdirBackend) -> Result<()> {
        printer.out(backend.status()?)
    }
}

/// What a store holds, as `pimdir status` reports it.
#[derive(Clone, Debug, Serialize, JsonSchema)]
#[serde(rename_all = "camelCase")]
pub struct PimdirStatusOutput {
    /// The account this client reads, `None` in a store grouping none.
    pub account: Option<String>,
    /// Every account the store groups collections under.
    pub accounts: Vec<String>,
    /// One row per calendar collection.
    pub calendars: Vec<PimdirCalendarStatus>,
    /// The writes to those calendars the store's sync parked, in queue
    /// order.
    pub parked: Vec<ParkedAction>,
    /// Every refusal standing in those calendars, per task and source.
    pub refused: Vec<PimdirRefusedStatus>,
}

/// One calendar's row in a [`PimdirStatusOutput`].
#[derive(Clone, Debug, Serialize, JsonSchema)]
#[serde(rename_all = "camelCase")]
pub struct PimdirCalendarStatus {
    /// The collection id.
    pub id: String,
    /// The collection display name.
    pub name: String,
    /// How many live items it holds.
    pub total: usize,
    /// How many of those carry a local body.
    pub hydrated: usize,
    /// How many creations are queued for it.
    ///
    /// They carry no public id until the store's owner applies them,
    /// so they list nowhere else.
    pub queued: usize,
    /// How many writes to it the store's sync parked.
    pub parked: usize,
}

/// One refused task in a [`PimdirStatusOutput`] (pimdir STORAGE §15.4).
#[derive(Clone, Debug, Serialize, JsonSchema)]
#[serde(rename_all = "camelCase")]
pub struct PimdirRefusedStatus {
    /// The tasklist holding the task, as a queue row names it.
    pub collection: String,
    /// The task, as `task read` takes it.
    pub item_id: String,
    /// The source whose server refused the change.
    pub source: String,
    /// The text the server gave.
    pub reason: String,
    /// When the refusal was recorded, RFC 3339.
    pub refused_at: String,
}

impl fmt::Display for PimdirStatusOutput {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let mut fields = Fields::default();

        match &self.account {
            Some(account) => fields.push("Reading account", text(account)),
            None => fields.push("Reading account", "none, the store groups no account"),
        }

        match self.accounts.as_slice() {
            [] => fields.push("Grouped accounts", "none"),
            accounts => fields.push("Grouped accounts", text(&accounts.join(", "))),
        }

        write!(f, "{fields}")?;

        if !self.calendars.is_empty() {
            let header = ["ID", "ITEMS", "DOWNLOADED", "QUEUED", "PARKED", "NAME"];
            let mut columns = Columns::new(header);

            for calendar in &self.calendars {
                columns.push([
                    text(&calendar.id).into_owned(),
                    calendar.total.to_string(),
                    calendar.hydrated.to_string(),
                    calendar.queued.to_string(),
                    calendar.parked.to_string(),
                    text(&calendar.name).into_owned(),
                ]);
            }

            writeln!(f)?;
            write!(f, "{columns}")?;
        }

        if !self.parked.is_empty() {
            let mut columns = Columns::new(["ROW", "KIND", "TASKLIST", "ERROR"]);

            for parked in &self.parked {
                columns.push([
                    text(&parked.handle).into_owned(),
                    text(&parked.kind).into_owned(),
                    text(&parked.collection).into_owned(),
                    text(&parked.error).into_owned(),
                ]);
            }

            writeln!(f)?;
            write!(f, "{columns}")?;
            writeln!(
                f,
                "Parked by the store's owner, never applied: see unfog pimdir queue cancel"
            )?;
        }

        if !self.refused.is_empty() {
            let mut columns = Columns::new(["TASK", "TASKLIST", "SOURCE", "REASON"]);

            for refused in &self.refused {
                columns.push([
                    text(&refused.item_id).into_owned(),
                    text(&refused.collection).into_owned(),
                    text(&refused.source).into_owned(),
                    text(&refused.reason).into_owned(),
                ]);
            }

            writeln!(f)?;
            write!(f, "{columns}")?;
            writeln!(
                f,
                "Refused by the server, held until the task is edited or removed"
            )?;
        }

        Ok(())
    }
}
