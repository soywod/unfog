//! # CalDAV PROPFIND
//!
//! The `unfog caldav propfind` command, a PROPFIND (RFC 4918 §9.1)
//! showing the collections under the resolved home-set with the
//! properties only CalDAV carries.

use std::fmt;

use anyhow::Result;
use clap::Parser;
use pimalaya_cli::{columns::Columns, printer::Printer, sanitize::text};
use schemars::JsonSchema;
use serde::Serialize;

use crate::caldav::client::CaldavClient;

/// List the CalDAV calendars under the resolved home-set.
///
/// Unlike the unified listing, this shows what only CalDAV carries: the
/// collection change tag, the sync token an incremental sync starts
/// from, and the component kinds the server accepts.
///
/// JSON output: `{"calendars": [{"id", "displayName", "description",
/// "color", "components", "ctag", "syncToken"}]}`.
#[derive(Debug, Parser)]
pub struct CaldavPropfindCommand;

impl CaldavPropfindCommand {
    pub fn execute(self, printer: &mut impl Printer, mut client: CaldavClient) -> Result<()> {
        let rows = client
            .list_calendars()?
            .into_iter()
            .map(|calendar| CalendarRow {
                id: calendar.id,
                display_name: calendar.display_name,
                description: calendar.description,
                color: calendar.color,
                components: calendar.components.into_iter().collect(),
                ctag: calendar.ctag,
                sync_token: calendar.sync_token,
            })
            .collect();

        printer.out(CaldavPropfindOutput { rows })
    }
}

/// The rendered CalDAV calendar listing.
#[derive(Clone, Debug, Serialize, JsonSchema)]
#[serde(rename_all = "camelCase")]
pub struct CaldavPropfindOutput {
    /// One row per calendar collection.
    #[serde(rename = "calendars")]
    pub rows: Vec<CalendarRow>,
}

/// One CalDAV calendar with the properties only CalDAV carries.
#[derive(Clone, Debug, Serialize, JsonSchema)]
#[serde(rename_all = "camelCase")]
pub struct CalendarRow {
    /// The last path segment of the collection URL.
    pub id: String,
    /// The DAV display name.
    pub display_name: Option<String>,
    /// The free-form description (RFC 4791 6.2.1).
    pub description: Option<String>,
    /// The display color (RFC 7986 5.9).
    pub color: Option<String>,
    /// The component kinds the collection accepts (RFC 4791 5.2.3).
    ///
    /// Empty means the server declares no restriction.
    pub components: Vec<String>,
    /// The collection change tag, bumped on every change.
    pub ctag: Option<String>,
    /// The RFC 6578 sync token an incremental sync starts from.
    pub sync_token: Option<String>,
}

impl fmt::Display for CaldavPropfindOutput {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let mut columns = Columns::new(["ID", "COLOR", "COMPONENTS", "NAME", "DESCRIPTION"]);

        for calendar in &self.rows {
            columns.push([
                text(&calendar.id).into_owned(),
                text(calendar.color.as_deref().unwrap_or_default()).into_owned(),
                text(&calendar.components.join(",")).into_owned(),
                text(calendar.display_name.as_deref().unwrap_or_default()).into_owned(),
                text(calendar.description.as_deref().unwrap_or_default()).into_owned(),
            ]);
        }

        write!(f, "{columns}")
    }
}
