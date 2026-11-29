//! # Pimdir status
//!
//! The `pimdir status` command and the report it renders.

use std::fmt;

use anyhow::Result;
use clap::Parser;
use pimalaya_cli::{printer::Printer, sanitize::text};
use schemars::JsonSchema;
use serde::Serialize;

use crate::{pimdir::backend::PimdirBackend, shared::item::ParkedAction};

/// Report what the local pimdir store holds.
///
/// Shows the account this client reads, every account the store groups
/// collections under, one row per calendar with how many of its items
/// carry a local body, how many creations are still queued and how many
/// writes the store's sync parked, then each parked write and why.
///
/// A calendar whose items list but do not read is waiting on a sync to
/// hydrate them, and this is where to see that coming. A parked write is
/// one the sync judged unappliable: it is never applied nor pushed, so
/// what it would have written is not there.
///
/// JSON output: `{"account", "accounts", "calendars": [{"id", "name",
/// "total", "hydrated", "queued", "parked"}], "parked": [{"row",
/// "tasklist", "action", "createdAt", "error"}]}`.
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

impl fmt::Display for PimdirStatusOutput {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        writeln!(f)?;

        match &self.account {
            Some(account) => writeln!(f, "Reading account: {}", text(account))?,
            None => writeln!(f, "Reading account: every account in the store")?,
        }

        match self.accounts.as_slice() {
            [] => writeln!(f, "Grouped accounts: none")?,
            accounts => writeln!(f, "Grouped accounts: {}", text(&accounts.join(", ")))?,
        }

        writeln!(f)?;

        for calendar in &self.calendars {
            write!(
                f,
                "  {} ({}): {}/{} items downloaded",
                text(&calendar.name),
                text(&calendar.id),
                calendar.hydrated,
                calendar.total
            )?;

            if calendar.queued > 0 {
                write!(f, ", {} queued for the next sync", calendar.queued)?;
            }

            match calendar.parked {
                0 => writeln!(f)?,
                parked => writeln!(f, ", {parked} parked")?,
            }
        }

        if self.parked.is_empty() {
            return Ok(());
        }

        writeln!(f)?;
        writeln!(f, "Parked by the sync, so never applied nor pushed:")?;

        for parked in &self.parked {
            writeln!(
                f,
                "  #{} {} into {}, queued {}: {}",
                parked.row,
                parked.action,
                text(&parked.tasklist),
                parked.created_at,
                text(&parked.error)
            )?;
        }

        Ok(())
    }
}
