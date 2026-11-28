//! # Vdir collection list
//!
//! The `unfog vdir list` command, showing every collection
//! directory under the configured home directory.

use std::fmt;

use anyhow::Result;
use clap::Parser;
use io_vdir::collection::VdirCollection;
use pimalaya_cli::{columns::Columns, printer::Printer, sanitize::text};
use schemars::JsonSchema;
use serde::Serialize;

use crate::vdir::client::VdirClient;

/// List on-disk vdir collections.
///
/// One row per directory directly under the configured home, with the
/// display name its metadata marker files carry.
///
/// JSON output: `{"collections": [{"id", "displayName", "path"}]}`.
#[derive(Debug, Parser)]
pub struct VdirCollectionListCommand;

impl VdirCollectionListCommand {
    pub fn execute(self, printer: &mut impl Printer, client: VdirClient) -> Result<()> {
        let collections = client.list_collections()?;
        let rows = collections.into_iter().map(CollectionRow::from).collect();
        printer.out(VdirCollectionListOutput { rows })
    }
}

/// The vdir collection listing.
#[derive(Clone, Debug, Serialize, JsonSchema)]
#[serde(rename_all = "camelCase")]
pub struct VdirCollectionListOutput {
    /// One row per collection directory.
    #[serde(rename = "collections")]
    pub rows: Vec<CollectionRow>,
}

impl fmt::Display for VdirCollectionListOutput {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let mut columns = Columns::new(["ID", "PATH", "NAME"]);

        for row in &self.rows {
            columns.push([
                text(&row.id).into_owned(),
                text(&row.path).into_owned(),
                text(row.display_name.as_deref().unwrap_or_default()).into_owned(),
            ]);
        }

        write!(f, "{columns}")
    }
}

/// One collection directory, as the listing renders it.
#[derive(Clone, Debug, Serialize, JsonSchema)]
#[serde(rename_all = "camelCase")]
pub struct CollectionRow {
    /// The directory name, which is the collection id.
    pub id: String,
    /// The name the `displayname` marker file carries, if any.
    pub display_name: Option<String>,
    /// The directory's absolute path.
    pub path: String,
}

impl From<VdirCollection> for CollectionRow {
    fn from(collection: VdirCollection) -> Self {
        Self {
            id: collection.id().to_owned(),
            display_name: collection.display_name.clone(),
            path: collection.path.as_str().to_owned(),
        }
    }
}
