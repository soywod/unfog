//! # Pimdir queue list
//!
//! The `pimdir queue list` command, listing the rows staged and the rows
//! the store's owner parked in the account's tasklists.

use std::fmt;

use anyhow::Result;
use clap::Parser;
use pimalaya_cli::{error::ItemError, listing::Listing, printer::Printer, sanitize};
use schemars::JsonSchema;
use serde::Serialize;

use crate::{error::ErrorCode, gtd::view::print_listing, pimdir::backend::PimdirBackend};

/// List the rows staged and the parked rows.
///
/// A write on pimdir waits in the store's queue until the sync engine
/// applies it. A task added lists at once with a `null` id and `queued`,
/// but has no id until then; this is where every staged row shows, of
/// every kind: the row handle to cancel it by, when it was queued, its
/// kind, the link id `task add` reported or the task it addresses, and
/// its summary.
///
/// A row the sync engine parked, refusing to apply it without an
/// operator, is listed `parked` with why: cancel it, or fix what parked
/// it. One the engine sent without learning its outcome is listed
/// `unconfirmed` instead: it may have taken effect.
///
/// A queued row the store cannot decode lists beside the others with why
/// in its error, until the sync engine parks it, and as an item error
/// naming its row and tasklist, the command then exiting 3.
///
/// JSON output: `{"actions": [<row>], "parked": [<row>], "errors": [{"id",
/// "code", "error", "sources"}]}`, each row, pending or parked, `{"row",
/// "handle", "kind", "collection", "linkId", "itemId", "producer",
/// "queuedAt", "attempts", "unconfirmed", "error", "summary"}`, as every
/// Pimalaya program prints a queue row.
#[derive(Debug, Parser)]
pub struct PimdirQueueListCommand {
    /// Tasklist to list, every one of the account's when omitted.
    #[arg(short = 'l', long = "tasklist", value_name = "TASKLIST")]
    pub tasklist: Option<String>,
}

impl PimdirQueueListCommand {
    /// Lists the staged rows and the parked ones, and prints them.
    pub fn execute(self, printer: &mut impl Printer, backend: PimdirBackend) -> Result<()> {
        let tasklist = self.tasklist.as_deref();
        let (actions, errors) = backend.pending_rows(tasklist)?;
        let parked = backend.parked_rows(tasklist)?;
        let partial = !errors.is_empty();

        let output = PimdirQueueListOutput {
            account: backend.name.clone(),
            tasklist: self.tasklist,
            actions,
            parked,
            errors,
        };

        print_listing(printer, output, partial)
    }
}

/// One row of the store's queue, pending or parked, in the one shape
/// every Pimalaya program prints it (pimalaya-cli's output contract, "A
/// queue row keeps one shape"), every key printed.
#[derive(Clone, Debug, Serialize, JsonSchema)]
#[serde(rename_all = "camelCase")]
pub struct PimdirQueueRow {
    /// The queue row id, which `pimdir queue show` and `cancel` take. It
    /// names a queued action, not an item: a creation has no id until the
    /// sync engine applies it.
    pub row: i64,
    /// The row's handle, its id under the store's identity (pimdir STORAGE
    /// §4.5), which `pimdir queue show` and `cancel` take and check, a
    /// restored copy of the store refusing it rather than another row.
    pub handle: String,
    /// The row's action as the store holds it, never re-spelled: `add`,
    /// `update`, `remove`, ...
    pub kind: String,
    /// The tasklist the row is queued on.
    pub collection: String,
    /// The link id of the item the row creates, the one `task add`
    /// reported, `null` when the row creates none.
    pub link_id: Option<String>,
    /// The id of the stored item the row addresses (an update, a removal,
    /// of a stored task), as `task list`
    /// prints it, `null` when it addresses none, a creation among them.
    pub item_id: Option<String>,
    /// The process that staged the row.
    pub producer: String,
    /// When the row was appended, stamped by the store's own clock.
    pub queued_at: String,
    /// How many times the sync engine tried the row.
    pub attempts: u64,
    /// Whether the row's outcome is unknown: the engine sent its request
    /// and cannot tell whether it took effect, so it may have.
    pub unconfirmed: bool,
    /// Why the row was parked, as the store records it, an unconfirmed
    /// row's beginning `unconfirmed: `; `null` while the row is pending.
    pub error: Option<String>,
    /// The summary of the body the row pins, else of the item it
    /// addresses, `null` when there is none to read.
    pub summary: Option<String>,
}

/// The `pimdir queue list` output.
#[derive(Clone, Debug, Serialize, JsonSchema)]
#[serde(rename_all = "camelCase")]
pub struct PimdirQueueListOutput {
    /// The name of the account listed.
    #[serde(skip)]
    pub account: String,
    /// The tasklist listed, `None` for every one of the account's.
    #[serde(skip)]
    pub tasklist: Option<String>,
    /// The pending rows, any kind.
    pub actions: Vec<PimdirQueueRow>,
    /// The parked rows, any kind.
    pub parked: Vec<PimdirQueueRow>,
    /// The error of each tasklist or row whose pending rows could not be
    /// decoded.
    pub errors: Vec<ItemError<ErrorCode>>,
}

impl fmt::Display for PimdirQueueListOutput {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let mut listing = Listing::new(&self.account, Some("pimdir"));
        listing.head("Tasklist", self.tasklist.as_deref().unwrap_or("all"));
        listing.empty = Some("Nothing queued nor parked");

        for queued in &self.actions {
            let what = queued.summary.as_deref().or(queued.item_id.as_deref());
            listing.items.push(cells(queued, "queued", what));
        }

        for parked in &self.parked {
            let state = match parked.unconfirmed {
                true => "unconfirmed",
                false => "parked",
            };
            listing
                .items
                .push(cells(parked, state, parked.error.as_deref()));
        }

        if !listing.items.rows.is_empty() {
            let cancel = String::from("unfog pimdir queue cancel <ROW>");
            listing.header.push(("Cancel", cancel));
        }

        for error in &self.errors {
            listing.errors.push(error);
        }

        write!(f, "{listing}")
    }
}

/// The text cells of `row`: its handle, its `state`, when it was queued, its
/// kind, its tasklist, then `last`.
fn cells(row: &PimdirQueueRow, state: &str, last: Option<&str>) -> [String; 6] {
    [
        sanitize::text(&row.handle).into_owned(),
        String::from(state),
        sanitize::text(&row.queued_at).into_owned(),
        sanitize::text(&row.kind).into_owned(),
        sanitize::text(&row.collection).into_owned(),
        sanitize::text(last.unwrap_or_default()).into_owned(),
    ]
}

#[cfg(test)]
mod tests {
    use serde_json::json;

    use super::{PimdirQueueListOutput, PimdirQueueRow};

    const STORE: &str = "e2646df031cd876334410c4df14ebd86";

    /// A row of `kind` in the tasklist `cal`, pending.
    fn row(row: i64, kind: &str) -> PimdirQueueRow {
        PimdirQueueRow {
            row,
            handle: format!("{STORE}.1.{row}"),
            kind: kind.into(),
            collection: "cal".into(),
            link_id: None,
            item_id: None,
            producer: "unfog".into(),
            queued_at: "2026-11-15T09:00:00Z".into(),
            attempts: 0,
            unconfirmed: false,
            error: None,
            summary: None,
        }
    }

    /// The rows print one line each under the account and the tasklist,
    /// the queued ones first, and the way to cancel one heads them; the
    /// JSON prints a pending and a parked row in one shape, every key
    /// present, as Himalaya, cardamum and calendula do.
    #[test]
    fn the_rows_print_under_the_way_to_cancel_one() {
        let output = PimdirQueueListOutput {
            account: "perso".into(),
            tasklist: None,
            actions: vec![
                PimdirQueueRow {
                    link_id: Some("call-bob@example.org".into()),
                    summary: Some("Call Bob".into()),
                    ..row(3, "add")
                },
                PimdirQueueRow {
                    item_id: Some("7".into()),
                    queued_at: "2026-11-15T09:05:00Z".into(),
                    ..row(4, "remove")
                },
            ],
            parked: vec![PimdirQueueRow {
                item_id: Some("5".into()),
                queued_at: "2026-11-14T09:00:00Z".into(),
                attempts: 1,
                error: Some("conflict".into()),
                summary: Some("Review".into()),
                ..row(2, "update")
            }],
            errors: Vec::new(),
        };

        let expected = "\
Account:   perso (pimdir)
Tasklist:  all
Cancel:    unfog pimdir queue cancel <ROW>

e2646df031cd876334410c4df14ebd86.1.3  queued  2026-11-15T09:00:00Z  add     cal  Call Bob
e2646df031cd876334410c4df14ebd86.1.4  queued  2026-11-15T09:05:00Z  remove  cal  7
e2646df031cd876334410c4df14ebd86.1.2  parked  2026-11-14T09:00:00Z  update  cal  conflict
";
        assert_eq!(output.to_string(), expected);

        let json = serde_json::to_value(&output).unwrap();
        assert_eq!(
            json["actions"][0],
            json!({
                "row": 3,
                "handle": format!("{STORE}.1.3"),
                "kind": "add",
                "collection": "cal",
                "linkId": "call-bob@example.org",
                "itemId": null,
                "producer": "unfog",
                "queuedAt": "2026-11-15T09:00:00Z",
                "attempts": 0,
                "unconfirmed": false,
                "error": null,
                "summary": "Call Bob",
            })
        );
        assert_eq!(
            json["parked"][0],
            json!({
                "row": 2,
                "handle": format!("{STORE}.1.2"),
                "kind": "update",
                "collection": "cal",
                "linkId": null,
                "itemId": "5",
                "producer": "unfog",
                "queuedAt": "2026-11-14T09:00:00Z",
                "attempts": 1,
                "unconfirmed": false,
                "error": "conflict",
                "summary": "Review",
            })
        );
    }

    /// An empty queue says so under its header.
    #[test]
    fn an_empty_queue_says_so() {
        let output = PimdirQueueListOutput {
            account: "perso".into(),
            tasklist: Some("cal".into()),
            actions: Vec::new(),
            parked: Vec::new(),
            errors: Vec::new(),
        };

        let expected = "\
Account:   perso (pimdir)
Tasklist:  cal

Nothing queued nor parked
";
        assert_eq!(output.to_string(), expected);
    }

    /// A row's tries are an unsigned count, as cardamum's and Himalaya's.
    #[test]
    fn the_attempts_are_an_unsigned_count() {
        let schema = schemars::schema_for!(PimdirQueueRow);
        let attempts = &schema.as_value()["properties"]["attempts"];

        assert_eq!(attempts["format"], "uint64", "{attempts}");
        assert_eq!(attempts["minimum"], 0, "{attempts}");
    }
}
