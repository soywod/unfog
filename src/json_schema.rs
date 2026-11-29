//! # JSON Schema registry
//!
//! Maps a CLI-invocation key, the command path joined with hyphens and
//! prefixed `unfog-`, to the JSON Schema of that command's `--json`
//! payload. [`JsonSchemaCommand`] writes one file per entry.
//!
//! Every data command appears, and so does every write: a `create`, an
//! `update`, a `done` or a `delete` answers the id it wrote, and an
//! abandoned edit is an outcome they report.
//!
//! Protocol-specific entries are gated behind the same cargo features as
//! their command modules, so the registry stays coherent under any
//! feature combination, none included.
//!
//! [`JsonSchemaCommand`]: pimalaya_cli::clap::commands::json_schema::JsonSchemaCommand

use pimalaya_cli::{
    account::{AccountCheckOutput, AccountListOutput},
    clap::commands::json_schema::JsonSchemaRegistry,
    error::ErrorReport,
};

use crate::error::ErrorCode;

/// Builds the command-to-schema registry consumed by `json-schema <DIR>`.
///
/// Each value describes the type the command hands to the printer, and
/// `unfog-item-error` an entry of the `errors` a listing spanning several
/// accounts prints, and `unfog-error` the failure object every command
/// prints instead.
pub fn registry() -> JsonSchemaRegistry {
    let mut registry = JsonSchemaRegistry::new("unfog", env!("CARGO_PKG_VERSION"));

    macro_rules! insert {
        ($key:expr, $ty:ty) => {
            registry.insert::<$ty>($key);
        };
    }

    insert!("unfog-gtd-capture", crate::gtd::capture::CaptureOutput);
    for view in ["inbox", "next", "waiting", "someday"] {
        insert!(format!("unfog-gtd-{view}"), crate::gtd::view::GtdViewOutput);
    }
    insert!("unfog-gtd-clarify", crate::gtd::clarify::ClarifyOutput);
    insert!("unfog-gtd-review", crate::gtd::review::ReviewOutput);
    insert!("unfog-task-start", crate::time::track::StartOutput);
    insert!("unfog-task-stop", crate::time::track::StopOutput);
    insert!("unfog-task-status", crate::time::track::StatusOutput);
    insert!("unfog-worktime", crate::time::worktime::WorktimeOutput);
    insert!("unfog-account-list", AccountListOutput);
    insert!("unfog-account-check", AccountCheckOutput<ErrorCode>);
    insert!(
        "unfog-account-capability",
        pimalaya_cli::capability::AccountCapabilityOutput
    );
    insert!(
        "unfog-tasklist-list",
        crate::shared::tasklist::list::TasklistListOutput
    );
    insert!(
        "unfog-tasklist-create",
        crate::shared::tasklist::create::TasklistCreateOutput
    );
    insert!(
        "unfog-tasklist-delete",
        crate::shared::tasklist::delete::TasklistDeleteOutput
    );
    insert!("unfog-tasklist-update", crate::shared::receipt::IdReceipt);
    insert!("unfog-task-list", crate::shared::task::list::TaskListOutput);
    insert!("unfog-task-read", crate::shared::task::read::TaskReadOutput);
    insert!(
        "unfog-task-add",
        crate::shared::task::create::TaskCreateOutput
    );
    insert!(
        "unfog-task-update",
        crate::shared::task::update::TaskUpdateOutput
    );
    insert!("unfog-task-done", crate::shared::task::done::TaskDoneOutput);
    insert!(
        "unfog-task-undone",
        crate::shared::task::done::TaskDoneOutput
    );
    insert!(
        "unfog-task-delete",
        crate::shared::task::delete::TaskDeleteOutput
    );
    insert!("unfog-import", crate::import::ImportOutput);

    #[cfg(feature = "caldav")]
    insert!(
        "unfog-caldav-discover",
        crate::caldav::discover::CaldavDiscoverOutput
    );

    #[cfg(feature = "caldav")]
    insert!(
        "unfog-caldav-propfind",
        crate::caldav::propfind::CaldavPropfindOutput
    );

    #[cfg(feature = "caldav")]
    for key in ["unfog-caldav-mkcalendar", "unfog-caldav-rmcol"] {
        insert!(key, crate::shared::receipt::IdReceipt);
    }

    #[cfg(feature = "pimdir")]
    insert!(
        "unfog-pimdir-status",
        crate::pimdir::status::PimdirStatusOutput
    );
    #[cfg(feature = "pimdir")]
    insert!(
        "unfog-pimdir-queue-list",
        crate::pimdir::queue::list::PimdirQueueListOutput
    );
    #[cfg(feature = "pimdir")]
    insert!(
        "unfog-pimdir-queue-show",
        crate::pimdir::queue::show::PimdirQueueShowOutput
    );
    #[cfg(feature = "pimdir")]
    insert!(
        "unfog-pimdir-queue-cancel",
        crate::pimdir::queue::cancel::PimdirQueueCancelOutput
    );

    #[cfg(feature = "vdir")]
    insert!(
        "unfog-vdir-list",
        crate::vdir::list::VdirCollectionListOutput
    );

    #[cfg(feature = "vdir")]
    for key in [
        "unfog-vdir-create",
        "unfog-vdir-delete",
        "unfog-vdir-rename",
    ] {
        insert!(key, crate::shared::receipt::IdReceipt);
    }

    insert!("unfog-item-error", crate::scope::Unreached);
    insert!("unfog-error", ErrorReport<ErrorCode>);

    registry
}

#[cfg(test)]
mod tests {
    use clap::CommandFactory;

    use crate::{cli::UnfogCli, json_schema::registry};

    /// The commands printing nothing a schema describes: the bare binary.
    const SILENT: &[&str] = &["unfog", "unfog-repl", "unfog-mcp"];

    #[test]
    fn every_payload_is_an_object() {
        assert_eq!(registry().non_object_roots(), Vec::<String>::new());
    }

    #[test]
    fn every_command_is_described() {
        let problems = registry().check(&UnfogCli::command(), SILENT);
        assert!(problems.is_empty(), "{}", problems.join("\n"));
    }
}
