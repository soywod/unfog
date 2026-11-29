//! # Receipts
//!
//! What a write prints when it names what it acted on and nothing more:
//! a collection a backend family created, renamed or deleted, a tasklist
//! updated.

use std::fmt;

use pimalaya_cli::sanitize;
use schemars::JsonSchema;
use serde::Serialize;

/// The receipt of a write naming one item or collection by its id.
#[derive(Clone, Debug, Serialize, JsonSchema)]
#[serde(rename_all = "camelCase")]
pub struct IdReceipt {
    /// The id of what was acted on, as it is after the write.
    pub id: String,
    /// What the text form says was done, as in `Calendar created`.
    #[serde(skip)]
    pub done: &'static str,
}

impl fmt::Display for IdReceipt {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        writeln!(f, "{}: {}", self.done, sanitize::text(&self.id))
    }
}
